package converseapp

import conversecore.*

import scala.collection.mutable
import scala.concurrent.{Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.timers.{clearInterval, setInterval, setTimeout}
import scala.util.{Failure, Success}

/** Owns audio output for the tab: splits text into speech chunks (markdown
  * stripped), synthesizes them via browser speechSynthesis or the server TTS
  * endpoint, and plays them. Agent replies queue across threads; an explicit
  * replay replaces that queue; while held, queued speech waits without
  * affecting playback already underway. Session-agnostic: callers drive their
  * own state from the returned future and `onChange` notifications.
  */
final class Player(
    rpcCall: js.Function2[String, js.Any, js.Promise[js.Dynamic]],
    onChange: () => Unit,
    // Each stretch of a reply that was heard, once the reply ends or is cut
    // off: its thread, whether it was session speech or a replay, and when the
    // stretch started and ended.
    onPlayback: (String, ActivitySource, Double, Double) => Unit
):
  private final case class QueuedSpeech(
      text: String,
      sourceThread: String,
      // The message on the page it comes from, as the caller names it, or null.
      message: String,
      source: ActivitySource,
      settled: Promise[Boolean]
  )

  private val TtsPath = "/api/v1/plugins/converse/http/tts"

  private var ttsMode: String = "browser"
  // Playback routes through this context; the owner creates it inside a user
  // gesture so autoplay policies do not block it. While null, server-TTS
  // playback is silently skipped (browser speechSynthesis is unaffected).
  private var audioContext: AudioContext = null
  private var speakingActive: Boolean    = false
  private var held: Boolean              = false
  private var currentThread: String      = null
  private var currentVoice: String       = null
  private var currentMessage: String     = null
  private var currentPiece: SpeechChunk  = null
  private var generation: Int            = 0
  private var currentAudio: js.Dynamic   = null
  private var currentStream: StreamedSpeech = null
  private var abortCtl: js.Dynamic       = null
  private var currentSettled: Promise[Boolean] = null
  private val queuedSpeech = mutable.Queue.empty[QueuedSpeech]
  private var heardTime: HeardTime = HeardTime.start
  // The audio clock when the current reply was last checked for sound.
  private var lastAudioTime: Double = Double.NaN
  // Stops checking whether the current reply is sounding, and reports what was
  // heard of it, at most once.
  private var finishPlayback: () => Unit = null

  private def debug(message: String): Unit =
    val _ = js.Dynamic.global.console.debug(s"[converse] $message")

  def setTtsMode(mode: String): Unit = ttsMode = mode

  /** How fast the browser's own voices speak, as a multiple of their natural
    * pace. Server providers' speed comes with their audio.
    */
  var browserVoiceSpeed: Double = SpeechSpeed.Natural

  // The most words one request to the speech provider may hold, if it has a
  // limit; a longer chunk is sent in pieces.
  private var wordsPerRequest: Option[Int] = None

  /** The speech provider in use, as the settings name it. */
  def setTtsProvider(provider: String): Unit =
    wordsPerRequest = GpuTtsProvider.named(provider).flatMap(_.wordsPerRequest)

  private var output: AudioOutput = null

  /** How call-style output reaches its audio element; used for outputs
    * opened from now on.
    */
  var callTransport: CallTransport = CallTransport.Direct

  /** Must be called inside a user gesture, so playback is allowed to start.
    * The context must be the player's alone: pausing suspends it.
    */
  def setAudioContext(ctx: AudioContext): Unit =
    if output != null then output.close()
    audioContext = ctx
    paused = false
    output = if ctx == null then null else AudioOutput.forThisDevice(ctx, callTransport, debug)

  /** The last way speech or playback failed, for diagnostics; null if none. */
  var lastFailure: String = null

  /** Which audio output replies play through, for diagnostics. */
  def outputReport: String = if output == null then null else output.report

  /** A reply is playing or paused partway. */
  def isSpeaking: Boolean = speakingActive

  private var paused = false

  def isPaused: Boolean = paused

  /** Holds the speech playing now exactly where it is, until [[resume]] or
    * [[stop]]; speech still to come waits behind it.
    */
  def pause(): Unit =
    if speakingActive && !paused then
      paused = true
      if audioContext != null then { val _ = audioContext.suspend() }
      if !js.isUndefined(js.Dynamic.global.speechSynthesis) then { val _ = js.Dynamic.global.speechSynthesis.pause() }
      onChange()

  def resume(): Unit =
    if paused then
      paused = false
      if audioContext != null then { val _ = audioContext.resume() }
      if !js.isUndefined(js.Dynamic.global.speechSynthesis) then { val _ = js.Dynamic.global.speechSynthesis.resume() }
      onChange()

  def isHeld: Boolean = held

  def setHeld(value: Boolean): Unit =
    held = value
    if !held then startNextQueuedSpeech()

  /** The threads with speech queued that has not started playing. */
  def queuedThreads: Set[String] = queuedSpeech.iterator.map(_.sourceThread).toSet

  /** The thread whose text is playing, or null when nothing is. */
  def speakingThread: String = currentThread

  /** The message on the page the speech playing comes from, as whoever asked
    * for the speech named it, or null when nothing is playing or it was not
    * named.
    */
  def speakingMessage: String = if currentThread == null then null else currentMessage

  /** The chunk of the reply being spoken right now, without stress marks, or
    * null when nothing is.
    */
  def speakingSentence: String = if currentPiece == null then null else currentPiece.withoutStressMarks

  /** The sentence being spoken right now as the message shows it, or null
    * when nothing is.
    */
  def speakingShownSentence: String = if currentPiece == null then null else currentPiece.shown

  /** The concrete persisted voice used by the current response, or null when
    * browser speech/default provider playback is active.
    */
  def speakingVoice: String = currentVoice

  /** Adds speech to the tab-wide FIFO queue. The future resolves when this
    * particular response finishes, or false if stop()/play() clears it.
    */
  def enqueue(text: String, sourceThread: String, message: String): Future[Boolean] =
    enqueueAs(text, sourceThread, message, ActivitySource.Session)

  /** Explicit replay is immediate: it clears queued agent speech first. */
  def play(text: String, sourceThread: String, message: String): Future[Boolean] =
    stop()
    enqueueAs(text, sourceThread, message, ActivitySource.Replay)

  private def enqueueAs(text: String, sourceThread: String, message: String, source: ActivitySource): Future[Boolean] =
    if Speech.splitSpeechChunks(text).isEmpty then Future.successful(true)
    else
      val settled = Promise[Boolean]()
      queuedSpeech.enqueue(QueuedSpeech(text, sourceThread, message, source, settled))
      startNextQueuedSpeech()
      settled.future

  /** Whether the current reply's audio is coming out now. Audio that is
    * scheduled is silent while the audio clock stands still, which the
    * context's state does not always tell.
    */
  private def isSounding: Boolean =
    if ttsMode == "server" then
      val audioTime = if audioContext == null then Double.NaN else audioContext.currentTime
      val advanced  = audioTime != lastAudioTime
      lastAudioTime = audioTime
      advanced && !paused && (currentAudio != null || (currentStream != null && currentStream.hasAudioPlaying))
    else
      !paused && !js.isUndefined(js.Dynamic.global.speechSynthesis) &&
        js.Dynamic.global.speechSynthesis.speaking.asInstanceOf[Boolean]

  /** Notes that the current reply's audio is starting. */
  private def markPlaying(gen: Int): Unit =
    if generation == gen then heardTime = heardTime.sample(js.Date.now(), sounding = true)

  private def startNextQueuedSpeech(): Unit =
    if !speakingActive && !held && queuedSpeech.nonEmpty then
      val item = queuedSpeech.dequeue()
      generation += 1
      val gen = generation
      speakingActive = true
      currentThread = item.sourceThread
      currentMessage = item.message
      currentVoice = null
      currentSettled = item.settled
      heardTime = HeardTime.start
      lastAudioTime = Double.NaN
      val sampling = setInterval(HeardTime.SampleEveryMs) {
        heardTime = heardTime.sample(js.Date.now(), isSounding)
      }
      var reported = false
      finishPlayback = () =>
        if !reported then
          reported = true
          clearInterval(sampling)
          heardTime
            .sample(js.Date.now(), sounding = false)
            .stretches
            .foreach(stretch => onPlayback(item.sourceThread, item.source, stretch.start, stretch.end))
      onChange()
      val done = resolveThreadVoice(item.sourceThread).zip(threadTitles(item.text)).flatMap { (voice, titles) =>
        if generation != gen then Future.unit
        else
          currentVoice = voice
          onChange()
          val chunks = Speech.splitSpeechChunks(item.text, titles)
          if ttsMode == "server" then
            val requests = wordsPerRequest.fold(chunks)(limit => chunks.flatMap(Speech.withinWords(_, limit)))
            speakServer(gen, requests, voice)
          else speakBrowser(gen, chunks, voice)
      }
      done.onComplete {
        case Success(_) if generation == gen =>
          finishPlayback()
          speakingActive = false
          currentThread = null
          currentVoice = null
          currentPiece = null
          if currentSettled eq item.settled then currentSettled = null
          if queuedSpeech.nonEmpty then startNextQueuedSpeech() else onChange()
          val _ = item.settled.trySuccess(true)
        case Failure(e) if generation == gen =>
          debug(s"speech failed: ${e.getMessage}")
          lastFailure = s"speech failed: ${e.getMessage}"
          finishPlayback()
          speakingActive = false
          currentThread = null
          currentVoice = null
          currentPiece = null
          if currentSettled eq item.settled then currentSettled = null
          if queuedSpeech.nonEmpty then startNextQueuedSpeech() else onChange()
          val _ = item.settled.tryFailure(e)
        case _ =>
          val _ = item.settled.trySuccess(false)
      }

  def stop(): Unit =
    if finishPlayback != null then finishPlayback()
    generation += 1
    queuedSpeech.dequeueAll(_ => true).foreach(_.settled.success(false))
    if currentSettled != null then
      val _ = currentSettled.trySuccess(false)
      currentSettled = null
    val wasActive = speakingActive
    speakingActive = false
    currentThread = null
    currentVoice = null
    currentPiece = null
    if abortCtl != null then { val _ = abortCtl.abort(); abortCtl = null }
    if !js.isUndefined(js.Dynamic.global.speechSynthesis) then { val _ = js.Dynamic.global.speechSynthesis.cancel() }
    if currentStream != null then
      currentStream.stop()
      currentStream = null
    if currentAudio != null then
      // An AudioBufferSourceNode stops with stop(); its onended settles the
      // playback future.
      try { val _ = currentAudio.stop() }
      catch { case _: Throwable => () }
      currentAudio = null
    if paused then
      paused = false
      if audioContext != null then { val _ = audioContext.resume() }
    if wasActive then onChange()

  private def delay(seconds: Double): Future[Unit] =
    if seconds <= 0 then Future.unit
    else
      val p = Promise[Unit]()
      val _ = setTimeout(seconds * 1000) { val _ = p.success(()) }
      p.future

  private def speakBrowser(gen: Int, chunks: List[SpeechChunk], voice: String): Future[Unit] =
    val all = chunks.toVector
    def speak(chunk: SpeechChunk): Future[Unit] =
      val p         = Promise[Unit]()
      val utterance = js.Dynamic.newInstance(js.Dynamic.global.SpeechSynthesisUtterance)(chunk.withoutStressMarks)
      if voice != null then
        val voices = js.Dynamic.global.speechSynthesis.getVoices().asInstanceOf[js.Array[js.Dynamic]]
        voices.find(v => v.voiceURI.asInstanceOf[String] == voice || v.name.asInstanceOf[String] == voice)
          .foreach(v => utterance.voice = v)
      utterance.rate = browserVoiceSpeed
      currentPiece = chunk
      onChange()
      utterance.onstart = js.Any.fromFunction1((_: js.Any) => markPlaying(gen))
      utterance.onend = js.Any.fromFunction1((_: js.Any) => { val _ = p.success(()) })
      utterance.onerror = js.Any.fromFunction1((_: js.Any) => { val _ = p.success(()) })
      val _ = js.Dynamic.global.speechSynthesis.speak(utterance)
      p.future
    def go(i: Int): Future[Unit] =
      if generation != gen || i >= all.length then Future.unit
      else
        takeMove(i, all.length, playing = false) match
          case Some(target) => go(target)
          case None =>
            pieceStartedAt = js.Date.now()
            speak(all(i)).flatMap { _ =>
              val moved = takeMove(i, all.length, playing = true)
              pieceStartedAt = Double.NaN
              moved match
                case Some(target) => go(target)
                // A move between pieces is from the one about to play.
                case None => delay(all(i).pauseSeconds).flatMap(_ => go(i + 1))
            }
    go(0).andThen { case _ => requestedMove = None }

  private def resolveThreadVoice(threadId: String): Future[String] =
    rpcCall("resolveThreadVoice", js.Dynamic.literal("threadId" -> threadId))
      .toFuture
      .map(result => result.voice.asInstanceOf[js.UndefOr[String]].getOrElse(null))
      .recover { case e =>
        debug(s"voice assignment failed: ${e.getMessage}")
        null
      }

  /** The titles of the bb threads `text` refers to, which it is spoken with;
    * a thread whose title cannot be read is left out.
    */
  private def threadTitles(text: String): Future[Map[String, String]] =
    val ids = Speech.threadsReferredTo(text)
    if ids.isEmpty then Future.successful(Map.empty)
    else
      rpcCall("threadTitles", js.Dynamic.literal("threadIds" -> js.Array(ids.toSeq*)))
        .toFuture
        .map(_.titles.asInstanceOf[js.Dictionary[String]].toMap)
        .recover { case e =>
          debug(s"thread titles failed: ${e.getMessage}")
          Map.empty
        }

  private def fetchTts(text: String, voice: String, signal: js.Any): Future[js.Dynamic] =
    val body = js.Dynamic.literal("text" -> text)
    if voice != null then body.updateDynamic("voice")(voice)
    js.Dynamic.global
      .fetch(
        TtsPath,
        js.Dynamic.literal(
          "method"  -> "POST",
          "headers" -> js.Dynamic.literal("content-type" -> "application/json"),
          "body"    -> js.JSON.stringify(body),
          "signal"  -> signal
        )
      )
      .asInstanceOf[js.Promise[js.Dynamic]]
      .toFuture
      .flatMap { response =>
        if !response.ok.asInstanceOf[Boolean] then
          // The body says who failed: the plugin's route answers with its own
          // reason, while a proxy between the page and bb answers with its own page.
          response.text().asInstanceOf[js.Promise[String]].toFuture
            .recover { case _ => "" }
            .flatMap { detail =>
              val shown = detail.trim.take(300)
              Future.failed(
                new RuntimeException(
                  s"TTS endpoint returned ${response.status}${if shown.isEmpty then "" else s": $shown"}"
                )
              )
            }
        else Future.successful(response)
      }

  /** A chunk's synthesized audio: streamed WAV is played as it arrives;
    * anything else (MP3 from some providers) is played once all of it is in.
    */
  private enum ChunkAudio:
    case Streamed(speech: StreamedSpeech)
    case Whole(blob: js.Dynamic)

    /** Completes once all of the chunk's audio has been received. */
    def arrived: Future[Unit] = this match
      case Streamed(speech) => speech.arrived
      case Whole(_)         => Future.unit

  private def requestChunk(text: String, voice: String, signal: js.Any): Future[ChunkAudio] =
    fetchTts(text, voice, signal).flatMap { response =>
      val contentType = Option(response.headers.get("content-type").asInstanceOf[String]).getOrElse("")
      if WavTypes.exists(contentType.startsWith) && audioContext != null then
        val playSpeed = Option(response.headers.get(SpeechSpeed.PlaySpeedHeader).asInstanceOf[String])
          .flatMap(_.toDoubleOption)
          .getOrElse(SpeechSpeed.Natural)
        Future.successful(ChunkAudio.Streamed(StreamedSpeech(audioContext, output.input, response.body, playSpeed)))
      else response.blob().asInstanceOf[js.Promise[js.Dynamic]].toFuture.map(ChunkAudio.Whole(_))
    }

  private val WavTypes = Seq("audio/wav", "audio/x-wav", "audio/wave", "audio/vnd.wave")

  /** Plays through the owner-supplied AudioContext (created inside a user
    * gesture), which is exempt from autoplay blocking — a standalone
    * Audio.play() minutes after the last user gesture gets rejected by
    * Firefox's autoplay policy and would silently skip every chunk.
    */
  private def playBlob(gen: Int, blob: js.Dynamic): Future[Unit] =
    if generation != gen || audioContext == null then Future.unit
    else
      val ctx = audioContext.asInstanceOf[js.Dynamic]
      blob
        .arrayBuffer()
        .asInstanceOf[js.Promise[js.Any]]
        .toFuture
        .flatMap { bytes =>
          ctx.decodeAudioData(bytes).asInstanceOf[js.Promise[js.Dynamic]].toFuture
        }
        .flatMap { decoded =>
          if generation != gen || audioContext == null then Future.unit
          else
            val p      = Promise[Unit]()
            val source = ctx.createBufferSource()
            source.buffer = decoded
            val _ = source.connect(output.input)
            currentAudio = source
            markPlaying(gen)
            source.onended = js.Any.fromFunction1 { (_: js.Any) =>
              if currentAudio eq source then currentAudio = null
              if !p.isCompleted then { val _ = p.success(()) }
            }
            val _ = source.start()
            p.future
        }
        .recover { case e =>
          debug(s"playback failed: ${e.getMessage}")
          lastFailure = s"playback failed: ${e.getMessage}"
        }

  private def playStreamed(gen: Int, speech: StreamedSpeech): Future[Unit] =
    if generation != gen then
      speech.stop()
      Future.unit
    else
      currentStream = speech
      speech
        .play(() => markPlaying(gen))
        .andThen { case _ => if currentStream eq speech then currentStream = null }
        .recover { case e =>
          debug(s"playback failed: ${e.getMessage}")
          lastFailure = s"playback failed: ${e.getMessage}"
        }

  /** Plays the chunks in order. Each chunk's synthesis is requested as soon
    * as the previous chunk's audio has all arrived, so it is generated while
    * that one plays. A chunk goes with its stress marks; the route drops them
    * for a voice that cannot stress a word.
    */
  // A move the user asked for within the reply playing, not yet made.
  private var requestedMove: Option[ReplyMove] = None
  // When the piece of the reply playing began, or NaN between pieces.
  private var pieceStartedAt: Double = Double.NaN

  /** Moves within the reply playing: the piece playing stops at once and
    * playback goes on from where the move leads; between pieces, the move is
    * made before the next one plays. Paused, the reply stays paused there.
    */
  def move(requested: ReplyMove): Unit =
    if speakingActive then
      requestedMove = Some(requested)
      if currentStream != null then currentStream.stop()
      if currentAudio != null then
        try { val _ = currentAudio.stop() }
        catch { case _: Throwable => () }
      if ttsMode != "server" && !js.isUndefined(js.Dynamic.global.speechSynthesis) then
        val _ = js.Dynamic.global.speechSynthesis.cancel()

  /** The piece to go on from after a move asked for while piece `current` of
    * `pieces` was playing (`playing`) or about to; None when none was asked.
    */
  private def takeMove(current: Int, pieces: Int, playing: Boolean): Option[Int] =
    requestedMove.map { requested =>
      requestedMove = None
      val playedMs = Option.when(playing && !pieceStartedAt.isNaN)(js.Date.now() - pieceStartedAt)
      ReplyMove.target(requested, current, pieces, playedMs)
    }

  private def speakServer(gen: Int, chunks: List[SpeechChunk], voice: String): Future[Unit] =
    val ctl = js.Dynamic.newInstance(js.Dynamic.global.AbortController)()
    abortCtl = ctl
    val all = chunks.toVector
    def request(i: Int): Future[ChunkAudio] = requestChunk(all(i).text, voice, ctl.signal)
    def discard(audio: ChunkAudio): Unit = audio match
      case ChunkAudio.Streamed(speech) => speech.stop()
      case ChunkAudio.Whole(_)         => ()
    // Goes on from piece `target`, using the audio already asked for when it
    // is the next one.
    def goOn(target: Int, i: Int, next: Future[ChunkAudio]): Future[Unit] =
      if next != null && target != i + 1 then next.foreach(discard)
      if generation != gen || target >= all.length then Future.unit
      else go(target, if target == i + 1 && next != null then next else request(target))
    def go(i: Int, requested: Future[ChunkAudio]): Future[Unit] =
      requested.flatMap { audio =>
        if generation != gen then
          discard(audio)
          Future.unit
        else
          takeMove(i, all.length, playing = false) match
            case Some(target) =>
              discard(audio)
              goOn(target, i, null)
            case None =>
              val next =
                if i + 1 < all.length then
                  audio.arrived.transformWith(_ => if generation == gen then request(i + 1) else Future.never)
                else null
              currentPiece = all(i)
              onChange()
              pieceStartedAt = js.Date.now()
              val played = audio match
                case ChunkAudio.Streamed(speech) => playStreamed(gen, speech)
                case ChunkAudio.Whole(blob)      => playBlob(gen, blob)
              played.flatMap { _ =>
                val moved = takeMove(i, all.length, playing = true)
                pieceStartedAt = Double.NaN
                moved match
                  case Some(target) => goOn(target, i, next)
                  case None =>
                    // A move between pieces is from the one about to play.
                    delay(all(i).pauseSeconds).flatMap { _ =>
                      goOn(takeMove(i + 1, all.length, playing = false).getOrElse(i + 1), i, next)
                    }
              }
      }
    val result = if all.isEmpty then Future.unit else go(0, request(0))
    result.andThen { case _ =>
      requestedMove = None
      if abortCtl eq ctl then abortCtl = null
    }
