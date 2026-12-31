package converseapp

import conversecore.*
import conversecore.VoiceState.{Off, On}

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel
import scala.scalajs.js.timers.{setInterval, setTimeout}
import scala.scalajs.js.typedarray.Float32Array
import scala.util.{Failure, Success}
import scala.util.control.NonFatal

given ExecutionContext = ExecutionContext.parasitic

/** One per browser tab. Owns the microphone, VAD, recording, upload, and
  * playback for a single active voice session bound to one thread; the React
  * composer components are thin views over this. The session survives
  * navigation: any mounted converse component relays realtime signals to this
  * singleton, which filters by session id.
  */
private final case class PendingUpload(
    sessionId: String,
    route: UtteranceRoute,
    blob: js.Dynamic,
    evidence: js.Dynamic,
    judgedFrames: js.Dynamic,
    interrupted: Option[ReplyInterruption.SpeakingReply],
    // Wall-clock bounds of the speech itself: when capture began, and the
    // last frame the detector took for speech.
    speechStartAt: Double,
    speechEndAt: Double
)

final class Controller(
    rpcCall: js.Function2[String, js.Any, js.Promise[js.Dynamic]],
    // For a small call that must still land when the page is closing.
    rpcCallOutlivingPage: js.Function2[String, js.Any, js.Promise[js.Dynamic]],
    createMicVad: js.Function1[js.Dynamic, js.Promise[js.Dynamic]],
    encodeWav: js.Function1[Float32Array, js.Any]
):
  // Audio kept from before speech is detected. Soft onsets detect late, and
  // the utterance recorder starts only on detection, so this must cover both.
  private val PreRollMs         = 1000.0
  // Speech transcribes fine at this Opus rate; the browser default is about four times it.
  private val UploadBitsPerSecond = 32_000
  private val AudioStartGraceMs = 1000.0

  // Session
  private var sessionId: String     = null
  private var threadId: String      = null
  // The running session as facts, or None while voice is off; what it is
  // doing is derived from them (see `state`), never stored.
  private var session: Option[VoiceSession[PendingUpload]] = None
  // How the last session ended, shown while voice is off.
  private var lastEnding: Option[VoiceState.Ending] = None
  // The state and activity that cues and listeners were last brought up to.
  private var shownState: VoiceState               = VoiceState.initial
  private var shownActivity: Option[AgentActivity] = None
  // A transient message for the user that is not a session ending: a failed
  // utterance, a routing problem, an agent error.
  private var notice: String        = null
  private var heardText: String     = null
  private var lastEventId: String   = null

  // Audio graph
  private var micStream: MediaStream        = null
  // The audio devices the browser offered when listening began, as
  // "kind: label", for diagnostics.
  private var audioDevices: js.Array[String] = js.Array()
  private var analysisStream: MediaStream   = null
  private var recordingStream: MediaStream  = null
  private var audioContext: AudioContext    = null
  // Replies play in a context of their own, so pausing one (by suspending
  // it) leaves the microphone running.
  private var playbackContext: AudioContext = null
  // The reply paused by speech that started during it, until that speech's
  // outcome is known.
  private var replyPause: Option[ReplyPause] = None
  private var speechDetector: SpeechDetector = null
  private var speechProbabilityThreshold: Double = 0.3
  private var endOfSpeechSilenceMs: Double = 3000.0
  private var mimeType: String              = ""
  private var frameCount: Int               = 0
  // What the speech detector saw in the last whole second, for the browser
  // report: whether the microphone delivers frames, and how speech-like they were.
  private var framesThisSecond: Int              = 0
  private var peakProbabilityThisSecond: Double  = 0.0
  private var microphoneFramesLastSecond: Int    = 0
  private var microphonePeakLastSecond: Double   = 0.0
  private var currentSpeechProbability: Double = 0.0
  // Sent with each recording, so how the detector judged it can be compared
  // with the audio itself.
  private val PreRollFrames = math.ceil(PreRollMs / 1000 / SpeechDetector.FrameSeconds).toInt
  private var frameLog      = DetectorFrameLog(PreRollFrames)

  // Recording
  private var previewRecorder: MediaRecorder      = null
  // Records the utterance itself as compressed audio while Silero captures
  // it as samples; the compressed file is what gets uploaded when it exists.
  private var utteranceRecorder: MediaRecorder    = null
  private var utteranceRecording: Promise[Option[js.Dynamic]] = null
  // A realtime signal is sent once and not kept, so the page's view of its
  // session is kept in step with the backend's records: while a recording is
  // unsettled or a reply is owed, the page asks for them every few seconds.
  private val SyncMs        = 4000
  private var syncInFlight  = false
  locally {
    val _ = setInterval(SyncMs) {
      if session.exists(s => s.outbox.unsettled.nonEmpty || s.awaitingReplies.nonEmpty) then syncWithBackend()
    }
  }
  private var previewDiscard: Boolean             = false
  private var previewSegmentStart: Double         = 0
  private var previewInFlight: Boolean            = false
  private var lastPreviewAt: Double               = 0
  private var previewBackoffUntil: Double         = 0
  private var previewRateLimitPauseMs: Option[Double] = None
  private var utteranceSeq: Int                   = 0
  private var utteranceRoute: UtteranceRoute      = null
  // The reply the user cut off by starting this capture, if any.
  private var captureInterrupted: Option[ReplyInterruption.SpeakingReply] = None
  private var captureStartedAt: Double = 0.0
  private var lastVoicedAt: Double     = 0.0
  private var interimText: String                 = null
  // What the backend is doing for this session, such as starting a service.
  private var progressText: String                = null
  private var interimSegments: List[String]       = Nil

  // The thread the app route currently shows (reported by mounted converse
  // components); utterances are routed here.
  private var viewedThread: String = null
  private var threadDisplayNamesById = js.Dictionary.empty[String]
  // Set while the New thread screen is in view (reported by its homepage
  // section); utterances then start a new thread instead of going to a thread.
  private var composeSurface: Option[UtteranceRoute.ComposeSurface] = None
  private var projectDisplayNamesById = js.Dictionary.empty[String]
  // Host navigation, captured from a React slot, for opening a thread voice
  // started. Null until the first thread surface mounts.
  private var navigateToThread: js.Function1[String, Unit] = null

  // Latest effective settings, pushed by the React bridge so the chrome-level
  // widget can start a session without access to hooks.
  private var startOptions: js.Dynamic = js.Dynamic.literal()

  // Playback is tab-wide rather than part of the voice-session state machine.
  private val player = new Player(rpcCall, () => playerChanged(), reportPlayback)

  /** Records a heard stretch of a reply as an activity span; sent so it still lands if the
    * page is closing.
    */
  private def reportPlayback(threadId: String, source: ActivitySource, startAt: Double, endAt: Double): Unit =
    if threadId != null then
      rpcCallOutlivingPage(
        "reportPlayback",
        js.Dynamic.literal(
          "id"        -> js.Dynamic.global.crypto.randomUUID().asInstanceOf[String],
          "sessionId" -> sessionId,
          "threadId"  -> threadId,
          "source"    -> source.code,
          "startAt"   -> startAt,
          "endAt"     -> endAt
        )
      ).toFuture.failed.foreach(e => warn(s"reportPlayback failed: ${e.getMessage}"))
  private val cues   = new SoundCuePlayer

  // Watches bb's UI thread, which this plugin's speech detector shares: a
  // one-second timer that fires late means the thread was blocked that long.
  // The backend logs each stall with what voice was doing, to tell whether
  // freezes of bb's window coincide with voice.
  private val StallReportMs = 1000.0
  private var lastWatchdogTick = js.Date.now()
  // Whether the page was hidden at any point since the last tick: the
  // browser throttles a hidden page's timers, so that tick's lateness is not
  // a stall.
  private var hiddenSinceLastTick = false
  // When the user last used the mouse, keyboard or touch screen on this page.
  private var lastInputAt = Double.NegativeInfinity
  locally {
    val noteInput: js.Function0[Unit] = () => lastInputAt = js.Date.now()
    for event <- List("pointerdown", "pointermove", "keydown", "wheel") do
      js.Dynamic.global.document.addEventListener(event, noteInput, js.Dynamic.literal("capture" -> true, "passive" -> true))
  }

  private def userAtScreen: Boolean =
    val document = js.Dynamic.global.document
    ScreenPresence.atScreen(
      pageVisible = document.visibilityState.asInstanceOf[String] == "visible",
      pageFocused = document.hasFocus().asInstanceOf[Boolean],
      msSinceInput = js.Date.now() - lastInputAt
    )

  locally {
    val _ = js.Dynamic.global.document.addEventListener(
      "visibilitychange",
      js.Any.fromFunction0 { () =>
        hiddenSinceLastTick = true
        debug(s"page ${js.Dynamic.global.document.visibilityState}")
      }
    )
    val _ = setInterval(1000) {
      val now  = js.Date.now()
      val late = now - lastWatchdogTick - 1000
      lastWatchdogTick = now
      microphoneFramesLastSecond = framesThisSecond
      // Rounded so the report changes, and is sent, only when the level does.
      microphonePeakLastSecond = (peakProbabilityThisSecond * 10).round / 10.0
      framesThisSecond = 0
      peakProbabilityThisSecond = 0.0
      reportBrowserState()
      val visibleThroughout =
        !hiddenSinceLastTick && js.Dynamic.global.document.visibilityState.asInstanceOf[String] == "visible"
      hiddenSinceLastTick = false
      if late > StallReportMs && visibleThroughout then
        rpcCall(
          "reportUiStall",
          js.Dynamic.literal(
            "lateMs"    -> late,
            "voice"     -> state.isOn,
            "phase"     -> state.runningPhase.fold("off")(_.name),
            "capturing" -> captureActive
          )
        ).toFuture.failed.foreach(e => warn(s"reportUiStall failed: ${e.getMessage}"))
    }
  }
  // Every mounted converse component forwards every signal, so a backend
  // start is acted on once.
  private var lastBackendStart: String = null

  // React 18 external-store contract: a stable snapshot object per change.
  private var listeners: List[js.Function0[Unit]] = Nil
  private var snapshot: js.Dynamic                = null
  refreshSnapshot()

  private def debug(message: String): Unit =
    val _ = js.Dynamic.global.console.debug(s"[converse] $message")

  private def warn(message: String): Unit =
    val _ = js.Dynamic.global.console.warn(s"[converse] $message")

  /** Where speech goes now: the route of the utterance being captured, else
    * the route the next utterance would take, decided by the same latch
    * that fixes it at capture start. None while off or when speech has
    * nowhere to go.
    */
  private def listeningRoute: Option[UtteranceRoute] =
    if !state.isOn then None
    else if captureActive then Option(utteranceRoute)
    else UtteranceRoute.latch(composeSurface, Option(currentTarget), Option(threadId))

  private def refreshSnapshot(): Unit =
    val listening       = listeningRoute
    val listeningThread = listening.flatMap(_.existingThreadId).orNull
    // The utterance being captured or transcribed keeps the route it was
    // captured for, even once speech would go elsewhere.
    val utterance =
      if utteranceRoute != null && (captureActive || state == On(SessionPhase.Transcribing)) then
        routeToJs(utteranceRoute)
      else null
    val newThreadProject = listening.collect { case UtteranceRoute.NewThread(projectId) => projectId }.orNull
    snapshot = js.Dynamic.literal(
      "on"                        -> state.isOn,
      "phase"                     -> state.runningPhase.map(_.name).orNull,
      "endedBecause"              -> lastEndingMessage.orNull,
      "listeningThread"           -> listeningThread,
      "listeningThreadDisplayName" -> threadDisplayName(listeningThread),
      "utterance"                 -> utterance,
      "viewed"                    -> viewedThread,
      "composeSurface"            -> composeSurface.isDefined,
      "newThreadProjectId"        -> newThreadProject,
      "newThreadProjectDisplayName" -> projectDisplayName(newThreadProject),
      "speakingThread"            -> player.speakingThread,
      "speakingMessage"           -> player.speakingMessage,
      "speakingSentence"          -> player.speakingShownSentence,
      "speakingThreadDisplayName" -> threadDisplayName(player.speakingThread),
      "speakingVoice"             -> player.speakingVoice,
      "notice"                    -> notice,
      "activity"                  -> activity.map(_.signalName).orNull,
      "heard"                     -> heardText,
      "interim"                   -> interimText,
      "progress"                  -> progressText,
      "speechProbability"         -> currentSpeechProbability,
      "speechProbabilityThreshold" -> speechProbabilityThreshold
    )
    listeners.foreach(_())
    reportBrowserState()

  private def routeToJs(route: UtteranceRoute): js.Dynamic = route match
    case UtteranceRoute.ToThread(id)        => js.Dynamic.literal("threadId" -> id, "projectId" -> null)
    case UtteranceRoute.NewThread(projectId) => js.Dynamic.literal("threadId" -> null, "projectId" -> projectId)

  private var lastReportedState: String = null

  /** Tells the backend what this page's session is doing whenever that
    * changes, so `bb converse status` can show it: the page's own state
    * cannot otherwise be seen from outside it.
    */
  private def reportBrowserState(): Unit =
    if sessionId != null then
      val report = js.Dynamic.literal(
        "phase"               -> state.runningPhase.map(_.name).orNull,
        "activity"            -> activity.map(_.signalName).orNull,
        "listeningThread"     -> listeningRoute.flatMap(_.existingThreadId).orNull,
        "capturing"           -> captureActive,
        "uploading"           -> outbox.uploading.map(_.id).orNull,
        "waitingUploads"      -> outbox.waiting.map(_.id).toJSArray,
        "unsettled"           -> outbox.unsettled.toJSArray,
        "awaitingReplies"     -> session.fold(js.Array[String]())(_.awaitingReplies.toJSArray),
        "repliesHeld"         -> player.isHeld,
        "playerSpeaking"      -> player.isSpeaking,
        "playerQueued"        -> player.queuedThreads.toJSArray,
        "notice"              -> notice,
        "userAgent"           -> js.Dynamic.global.navigator.userAgent,
        "audioOutput"         -> player.outputReport,
        "microphone"          -> Option(micStream).flatMap(_.getTracks().headOption).map(_.label).orNull,
        "microphoneTrack"     -> Option(micStream).flatMap(_.getTracks().headOption).map(t =>
          s"${t.readyState}${if t.muted then ", muted" else ""}${if t.enabled then "" else ", disabled"}"
        ).orNull,
        "microphoneFramesLastSecond" -> microphoneFramesLastSecond,
        "microphonePeakSpeechProbabilityLastSecond" -> microphonePeakLastSecond,
        "playbackContext"     -> Option(playbackContext).map(_.state).orNull,
        "playerFailure"       -> player.lastFailure,
        "audioDevices"        -> audioDevices
      )
      val json = js.JSON.stringify(report)
      if json != lastReportedState then
        lastReportedState = json
        rpcCall("reportBrowserState", js.Dynamic.literal("sessionId" -> sessionId, "state" -> report))
          .toFuture
          .failed
          .foreach(e => warn(s"reportBrowserState failed: ${e.getMessage}"))

  private def lastEndingMessage: Option[String]  = state match
    case Off(ending) => ending.flatMap(_.message)
    case On(_)       => None

  /** What the page shows: the running session's derived phase, or off. */
  private def state: VoiceState = session.fold(Off(lastEnding))(running => On(running.phase))
  private def activity: Option[AgentActivity]    = session.flatMap(_.activity)
  private def captureActive: Boolean            = session.exists(_.capturing)
  private def outbox: Outbox[PendingUpload]     = session.fold(Outbox.empty)(_.outbox)

  /** Applies a change to the running session and brings everything that
    * follows from it up to date.
    */
  private def update(change: VoiceSession[PendingUpload] => VoiceSession[PendingUpload]): Unit =
    session = session.map(change)
    settle()

  /** Plays the cue for any change in state or activity since last time, holds
    * or releases replies to match, and notifies listeners.
    */
  private def settle(): Unit =
    val next         = state
    val nextActivity = activity
    if next != shownState then
      debug(s"state: $shownState -> $next")
      cues.onStateChange(shownState, next, nextActivity)
    else if nextActivity != shownActivity then
      debug(s"activity: ${nextActivity.fold("none")(_.signalName)}")
      cues.onActivity(next, nextActivity)
    shownState = next
    shownActivity = nextActivity
    syncReplyHold()
    refreshSnapshot()

  private def turnOff(end: VoiceSessionRestore.SessionEnd, detail: String = null): Unit =
    session = None
    lastEnding = Some(VoiceState.Ending(end, Option(detail)))
    settle()

  private def playerChanged(): Unit =
    // A reply stopped some other way (replaced by a replay, say) ends its pause.
    if !player.isSpeaking then replyPause = None
    if session.isDefined then update(_.playingNow(player.isSpeaking && !player.isPaused)) else refreshSnapshot()

  /** Pauses the running session, or resumes it when paused. Paused, nothing
    * the user says is recorded (speech being captured is dropped) and replies
    * wait, the one playing stopped where it was; resumed, the reply goes on
    * from there and the session listens again.
    */
  def togglePause(): Unit =
    session.foreach { running =>
      if running.paused then
        debug("resumed")
        update(_.pausedNow(false))
        player.resume()
      else
        debug("paused")
        if captureActive then abandonCapture()
        // A pause the user asked for outlasts any pause speech began.
        replyPause = None
        player.pause()
        update(_.pausedNow(true))
    }

  /** Moves within the reply being spoken; see [[ReplyMove]]. */
  def moveInReply(move: ReplyMove): Unit =
    debug(s"move in reply: $move")
    player.move(move)

  private def syncReplyHold(): Unit =
    val hold = session.exists(_.holdsReplies)
    if hold != player.isHeld then player.setHeld(hold)

  def subscribe(cb: js.Function0[Unit]): js.Function0[Unit] =
    listeners = cb :: listeners
    () => listeners = listeners.filterNot(_ eq cb)

  def getSnapshot(): js.Dynamic = snapshot

  /** The thread currently in view. Mount order is not a reliable proxy: bb
    * keeps previously visited thread surfaces mounted, so returning to a
    * thread mounts nothing new and a stale thread would win.
    */
  def noteViewed(tid: String): Unit =
    if tid != null && tid != viewedThread then
      viewedThread = tid
      if sessionId != null then retarget() else refreshSnapshot()

  private def threadDisplayName(tid: String): String =
    if tid == null then null else threadDisplayNamesById.getOrElse(tid, tid)

  private def projectDisplayName(projectId: String): String =
    if projectId == null then null else projectDisplayNamesById.getOrElse(projectId, projectId)

  def setThreadDisplayNames(namesByThreadId: js.Dictionary[String]): Unit =
    threadDisplayNamesById = namesByThreadId
    refreshSnapshot()

  def setProjectDisplayNames(namesByProjectId: js.Dictionary[String]): Unit =
    projectDisplayNamesById = namesByProjectId
    refreshSnapshot()

  /** The New thread screen is in view; `projectId` is its selected project. */
  def noteComposeSurface(projectId: String | Null): Unit =
    composeSurface = Some(UtteranceRoute.ComposeSurface(Option(projectId).filter(_.nonEmpty)))
    refreshSnapshot()

  def leaveComposeSurface(): Unit =
    composeSurface = None
    refreshSnapshot()

  def setNavigateToThread(navigate: js.Function1[String, Unit]): Unit =
    navigateToThread = navigate

  private def openThread(tid: String): Unit =
    if navigateToThread != null then navigateToThread(tid)

  def configure(opts: js.Dynamic): Unit =
    startOptions = opts
    player.setTtsMode(opts.ttsMode.asInstanceOf[js.UndefOr[String]].getOrElse("browser"))
    player.setTtsProvider(opts.ttsProvider.asInstanceOf[js.UndefOr[String]].getOrElse(""))
    player.browserVoiceSpeed = opts.browserVoiceSpeed.asInstanceOf[js.UndefOr[Double]].getOrElse(SpeechSpeed.Natural)
    val transport = CallTransport.fromSetting(opts.callAudioOutput.asInstanceOf[js.UndefOr[String]].getOrElse(""))
    player.callTransport = transport
    cues.callTransport = transport
    opts.soundCues.asInstanceOf[js.UndefOr[js.Dynamic]].foreach { soundCues =>
      SoundCueSettings.fromUnchecked(SoundCueSettingsJson.read(soundCues)) match
        case Right(settings) => cues.configure(settings)
        case Left(message)   => debug(s"sound cue settings rejected: $message")
    }

  /** Plays one cue's configured sound on demand, ignoring whether it is enabled. */
  def previewCue(settingKey: String): Unit =
    SoundCue.values.find(_.settingKey == settingKey).foreach(cues.preview)

  /** Plays an unsaved cue configuration exactly as a session would; a
    * repeating cue keeps sounding until `stopAudition`. Returns the reason
    * the configuration was rejected, or null.
    */
  def auditionCue(settingKey: String, config: js.Dynamic): String =
    SoundCue.values.find(_.settingKey == settingKey).fold(s"unknown cue $settingKey") { cue =>
      SoundCueSettings.checkCue(cue, SoundCueSettingsJson.readCue(config)) match
        case Right(setting) => cues.audition(setting); null
        case Left(message)  => message
    }

  def stopAudition(): Unit = cues.stopAudition()

  /** Start a session targeting the thread currently in view. */
  def startViewed(): Unit =
    if viewedThread == null && composeSurface.isEmpty then
      notice = "open a thread first"
      refreshSnapshot()
    else startSession(storedRestoreIntent.map(_.sessionId).getOrElse(freshSessionId()), viewedThread, startOptions)

  private def currentTarget: String =
    if viewedThread != null then viewedThread else threadId

  private def retarget(): Unit =
    val target = currentTarget
    if target != null && target != threadId then
      debug(s"routing target -> $target")
      threadId = target
      refreshSnapshot()

  // ---------------------------------------------------------------- session

  private def ensureAudioContext(): Unit =
    if audioContext == null then
      audioContext = new AudioContext
      playbackContext = new AudioContext
      player.setAudioContext(playbackContext)
    val _ = audioContext.resume()
    if !player.isPaused then { val _ = playbackContext.resume() }
    cues.ensureReady()

  private val RestoreIntentKey = "converse.voiceSessionRestore"

  private def restoreStorage: js.Dynamic = js.Dynamic.global.window.sessionStorage

  private def rememberForRestore(intent: VoiceSessionRestore.Intent): Unit =
    val _ = restoreStorage.setItem(RestoreIntentKey, VoiceSessionRestore.encode(intent))

  private def forgetRestore(): Unit =
    val _ = restoreStorage.removeItem(RestoreIntentKey)

  private def storedRestoreIntent: Option[VoiceSessionRestore.Intent] =
    Option(restoreStorage.getItem(RestoreIntentKey).asInstanceOf[String]).flatMap(VoiceSessionRestore.decode)

  private def freshSessionId(): String = js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]

  def start(newThreadId: String, opts: js.Dynamic): Unit =
    startSession(freshSessionId(), newThreadId, opts)

  /** Bring back the session a previous frontend generation was unloaded under. */
  def resumeInterruptedSession(): Unit =
    storedRestoreIntent.foreach { intent =>
      debug(s"resuming session ${intent.sessionId} after the frontend was reloaded")
      startSession(intent.sessionId, intent.threadId.orNull, js.JSON.parse(intent.startOptionsJson), restoring = true)
    }

  // With RetryBackoff's delays, about a minute of attempts.
  private val SessionRegistrationAttempts = 6

  private def startSession(sess: String, newThreadId: String, opts: js.Dynamic, restoring: Boolean = false): Unit =
    // What throws here would otherwise only reach the browser's console,
    // leaving a button that seems to do nothing.
    try beginSession(sess, newThreadId, opts, restoring)
    catch { case NonFatal(e) => startFailed(e) }

  private def startFailed(e: Throwable): Unit =
    debug(s"start failed: ${e.getMessage}")
    endSession(VoiceSessionRestore.SessionEnd.Failed, Some(s"start failed: ${e.getMessage}"))
    closeAudioContext()
    turnOff(VoiceSessionRestore.SessionEnd.Failed, s"could not start voice: ${e.getMessage}")

  private def beginSession(sess: String, newThreadId: String, opts: js.Dynamic, restoring: Boolean): Unit =
    stopInternal(VoiceSessionRestore.SessionEnd.Superseded)
    // Created synchronously inside the click's user gesture: an AudioContext
    // created after an await can start (and stay) suspended under autoplay
    // policies, which reads as permanent silence.
    ensureAudioContext()
    sessionId = sess
    threadId = newThreadId
    notice = null
    heardText = null
    interimText = null
    progressText = null
    utteranceRoute = null
    lastEventId = null
    rememberForRestore(VoiceSessionRestore.Intent(sess, Option(newThreadId), js.JSON.stringify(opts)))
    val ttsMode = opts.ttsMode.asInstanceOf[js.UndefOr[String]].getOrElse("browser")
    player.setTtsMode(ttsMode)
    player.setTtsProvider(opts.ttsProvider.asInstanceOf[js.UndefOr[String]].getOrElse(""))
    speechProbabilityThreshold = opts.speechProbabilityThreshold
      .asInstanceOf[js.UndefOr[Double]]
      .filter(t => t > 0.05 && t <= 1.0)
      .getOrElse(0.3)
    endOfSpeechSilenceMs = opts.endOfSpeechSilenceMs
      .asInstanceOf[js.UndefOr[Double]]
      .filter(ms => ms >= 32.0)
      .getOrElse(3000.0)
    session = Some(VoiceSession.starting)
    lastEnding = None
    settle()
    debug(
      s"starting session $sess for thread $newThreadId " +
        s"(tts=$ttsMode speechProbabilityThreshold=$speechProbabilityThreshold " +
        s"endSilenceMs=$endOfSpeechSilenceMs)"
    )
    // Right after a plugin reload the reloaded page can call the backend
    // before it has registered its handlers again, so registering is retried
    // for a while before the start counts as failed.
    def register(attempt: Int): Future[js.Dynamic] =
      // `how` and `attempt` are only logged, to show whether a restore needed
      // the retries.
      rpcCall(
        "startSession",
        js.Dynamic.literal(
          "sessionId" -> sess,
          "threadId"  -> newThreadId,
          "how"       -> (if restoring then "restore" else "start"),
          "attempt"   -> attempt
        )
      ).toFuture.recoverWith {
        case e if attempt < SessionRegistrationAttempts && sessionId == sess =>
          val delayMs = RetryBackoff.delayBeforeRetry(attempt)
          debug(s"startSession failed (attempt $attempt, retrying in ${delayMs}ms): ${e.getMessage}")
          val retried = Promise[js.Dynamic]()
          val _ = setTimeout(delayMs.toDouble) { retried.completeWith(register(attempt + 1)) }
          retried.future
      }
    val started =
      for
        _      <- register(attempt = 1)
        stream <- js.Dynamic.global.navigator.mediaDevices
                    .getUserMedia(
                      js.Dynamic.literal(
                        "audio" -> js.Dynamic.literal(
                          "echoCancellation" -> true,
                          "noiseSuppression" -> true,
                          // Off so that a voice far from the microphone stays
                          // quieter than the user's: with it on, background
                          // talk was recorded as loud as the user's speech.
                          "autoGainControl"  -> false
                        )
                      )
                    )
                    .asInstanceOf[js.Promise[MediaStream]]
                    .toFuture
      yield stream
    started.onComplete {
      case _ if sessionId != sess => // superseded while starting
      case Success(stream)        => beginListening(stream, sess)
      case Failure(e)             => startFailed(e)
    }

  private def beginListening(stream: MediaStream, sess: String): Unit =
    if audioContext == null then stream.getTracks().foreach(_.stop()) // stopped while starting
    else
      micStream = stream
      analysisStream = stream.cloneStream()
      js.Dynamic.global.navigator.mediaDevices.enumerateDevices().asInstanceOf[js.Promise[js.Array[js.Dynamic]]]
        .toFuture
        .foreach { devices =>
          audioDevices = devices
            .filter(d => d.kind.asInstanceOf[String].startsWith("audio"))
            .map(d => s"${d.kind}: ${d.label}")
          reportBrowserState()
        }
      audioContext.resume().toFuture.onComplete { result =>
        val state = if audioContext == null then "closed" else audioContext.state
        debug(s"audio context state after resume: $state ($result)")
      }
      // Replies' context starts suspended too when the session was restored
      // without a user gesture; the microphone being open lets it resume.
      if !player.isPaused then { val _ = playbackContext.resume() }
      // Checked on a timer: a browser that wants a user gesture first leaves
      // resume() pending rather than rejecting it.
      val _ = setTimeout(AudioStartGraceMs) {
        if sessionId == sess && audioContext != null && audioContext.state == "suspended" then
          pauseUntilUserGesture()
      }
      recordingStream = PreRollRecordingStream.build(
        preRollMilliseconds = PreRollMs,
        source = audioContext.createMediaStreamSource(micStream),
        createDelay = seconds => audioContext.createDelay(seconds),
        setDelaySeconds = (delay, seconds) => delay.delayTime.value = seconds,
        createDestination = () => audioContext.createMediaStreamDestination(),
        connectSourceToDelay = (source, delay) => { val _ = source.connect(delay) },
        connectDelayToDestination = (delay, destination) => { val _ = delay.connect(destination) },
        streamFromDestination = _.stream
      )
      frameLog = DetectorFrameLog(PreRollFrames)
      mimeType = List("audio/webm;codecs=opus", "audio/webm", "audio/mp4", "audio/ogg;codecs=opus")
        .find(MediaRecorderStatic.isTypeSupported)
        .getOrElse("")
      SpeechDetector.create(
        stream = analysisStream,
        audioContext = audioContext,
        positiveSpeechThreshold = speechProbabilityThreshold,
        endOfSpeechSilenceMs = endOfSpeechSilenceMs,
        createMicVad = createMicVad,
        encodeWav = encodeWav,
        onFrame = handleSpeechFrame,
        onEvent = handleSpeechDetectorEvent
      ).onComplete {
        case Success(detector) if sessionId == sess =>
          speechDetector = detector
          debug(s"listening (preview recorder mime: ${if mimeType.isEmpty then "(browser default)" else mimeType})")
          retarget()
          update(_.ready)
        case Success(detector) =>
          detector.destroy().failed.foreach(_ => ())
        case Failure(e) if sessionId == sess =>
          debug(s"speech detector failed to start: ${e.getMessage}")
          stopInternal(VoiceSessionRestore.SessionEnd.Failed, Some(s"speech detection failed to start: ${e.getMessage}"))
          turnOff(VoiceSessionRestore.SessionEnd.Failed, s"could not start speech detection: ${e.getMessage}")
        case Failure(_) => ()
      }

  def stop(): Unit =
    debug("stopped by user")
    stopInternal(VoiceSessionRestore.SessionEnd.StoppedByUser)
    notice = null
    turnOff(VoiceSessionRestore.SessionEnd.StoppedByUser)

  private def pauseUntilUserGesture(): Unit =
    debug("audio context still suspended; pausing until the user clicks")
    stopInternal(VoiceSessionRestore.SessionEnd.PausedUntilUserGesture)
    turnOff(VoiceSessionRestore.SessionEnd.PausedUntilUserGesture)

  /** End the session because the plugin's frontend is unloading; the next
    * frontend generation resumes it.
    */
  def teardown(): Unit =
    debug("frontend unloading; the session resumes on the next mount")
    stopInternal(VoiceSessionRestore.SessionEnd.FrontendUnloaded)
    notice = null
    turnOff(VoiceSessionRestore.SessionEnd.FrontendUnloaded)

  private def closeAudioContext(): Unit =
    if audioContext != null then
      val contexts = Seq(audioContext, playbackContext)
      audioContext = null
      playbackContext = null
      player.setAudioContext(null)
      contexts.foreach(_.close().toFuture.failed.foreach(_ => ()))

  private def stopInternal(end: VoiceSessionRestore.SessionEnd, detail: Option[String] = None): Unit =
    replyPause = None
    player.stop()
    abandonCapture()
    session = None
    if speechDetector != null then
      val detector = speechDetector
      speechDetector = null
      detector.destroy().failed.foreach(_ => ())
    if recordingStream != null then { recordingStream.getTracks().foreach(_.stop()); recordingStream = null }
    if micStream != null then { micStream.getTracks().foreach(_.stop()); micStream = null }
    if analysisStream != null then { analysisStream.getTracks().foreach(_.stop()); analysisStream = null }
    closeAudioContext()
    heardText = null
    interimText = null
    progressText = null
    utteranceRoute = null
    currentSpeechProbability = 0.0
    endSession(end, detail)

  /** Ends the session here and tells the backend why, so every ending is in
    * its log: one that stops the server's session too, or one it is only told
    * about.
    */
  private def endSession(end: VoiceSessionRestore.SessionEnd, detail: Option[String] = None): Unit =
    if sessionId != null then
      val sess = sessionId
      sessionId = null
      threadId = null
      val call = if end.notifiesServer then "stopSession" else "reportSessionEnd"
      rpcCallOutlivingPage(call, js.Dynamic.literal("sessionId" -> sess, "end" -> end.toString, "detail" -> detail.orNull))
        .toFuture
        .failed
        .foreach(e => warn(s"$call failed: ${e.getMessage}"))
      if !end.keepsIntent then forgetRestore()

  // ------------------------------------------------------- speech detection

  private def handleSpeechFrame(frame: SpeechDetectorFrame): Unit =
    currentSpeechProbability = frame.speechProbability
    frameLog.record(JudgedFrame(frame.speechProbability, frame.rms, js.Date.now()))
    if captureActive && frame.speechProbability >= speechProbabilityThreshold then lastVoicedAt = js.Date.now()
    frameCount += 1
    framesThisSecond += 1
    peakProbabilityThisSecond = peakProbabilityThisSecond.max(frame.speechProbability)
    // Silero V5 frames are 32ms; update the UI around 6Hz rather than render
    // for every inference result.
    if frameCount % 5 == 0 then refreshSnapshot()
    // Continuous speech never reaches a pause-based preview point.
    if captureActive && previewRecorder != null && !previewInFlight
      && js.Date.now() >= previewBackoffUntil
      && js.Date.now() - previewSegmentStart >= 3500
    then rotatePreviewRecorder()

  private def handleSpeechDetectorEvent(event: SpeechDetectorEvent): Unit =
    debug(s"speech detector: $event")
    event match
      case SpeechDetectorEvent.CandidateStart =>
        if beginCapture() then update(_.captureAt(CaptureStage.Candidate))
      case SpeechDetectorEvent.CandidateAbandoned(evidence) =>
        reportDiscardedCapture(evidence)
        abandonCapture()
      case SpeechDetectorEvent.SpeechStart =>
        if beginCapture() then
          if player.isSpeaking then
            // Paused, not stopped: the sound may not be speech at all, and
            // its outcome decides (see settleReplyPause).
            debug("barge-in: pausing playback")
            captureInterrupted = Option(player.speakingThread).map(
              ReplyInterruption.SpeakingReply(_, Option(player.speakingSentence).getOrElse(""), userAtScreen)
            )
            replyPause = Some(replyPause.fold(ReplyPause.forSpeech)(_.speechStarted))
            player.pause()
          update(_.captureAt(CaptureStage.Speech))
      case SpeechDetectorEvent.PreviewPoint =>
        // Previews are best-effort extra transcription load; throttle them so
        // they can never rate-limit the provider out from under final submits.
        val now = js.Date.now()
        if previewRecorder != null && !previewInFlight && now >= previewBackoffUntil
          && now - lastPreviewAt >= 3000
        then rotatePreviewRecorder()
      case SpeechDetectorEvent.SpeechEnd(recording, evidence) =>
        if captureActive then
          update(_.captureAt(CaptureStage.Finishing))
          stopPreviewRecorder()
          debug(s"utterance captured (${recording.size.asInstanceOf[Double]} bytes)")
          // Taken now: the next capture may begin before the recording is finished.
          val (speechStartAt, speechEndAt) = (captureStartedAt, lastVoicedAt)
          val judgedFrames                 = judgedFramesToJs(frameLog.endCapture(), speechStartAt)
          finishUtteranceRecorder().foreach { compressed =>
            enqueueUpload(compressed.getOrElse(recording), evidenceToJs(evidence), judgedFrames, speechStartAt, speechEndAt)
          }

  // -------------------------------------------------------------- recording

  /** Starts capturing, unless already; false when it cannot (no microphone
    * stream, the session is paused, or nowhere to send the speech).
    */
  private def beginCapture(): Boolean =
    if captureActive then true
    else if recordingStream == null || session.exists(_.paused) then false
    else
      UtteranceRoute.latch(composeSurface, Option(currentTarget), Option(threadId)) match
        case None =>
          notice = "pick a project to start a new thread by voice"
          refreshSnapshot()
          false
        case Some(route) =>
          utteranceRoute = route
          captureInterrupted = None
          captureStartedAt = js.Date.now()
          lastVoicedAt = captureStartedAt
          frameLog.beginCapture()
          noteCapture(active = true)
          utteranceSeq += 1
          interimText = null
          interimSegments = Nil
          startPreviewRecorder()
          startUtteranceRecorder()
          debug("capture started")
          true

  private def abandonCapture(): Unit =
    replyPause.foreach(pause => settleReplyPause(pause.captureEnded(tooLongToSend = false)))
    if captureActive then noteCapture(active = false)
    frameLog.abandonCapture()
    update(_.captureAt(CaptureStage.Idle))
    stopPreviewRecorder()
    discardUtteranceRecorder()
    captureInterrupted = None
    debug("capture discarded")

  /** Tell the backend an utterance is being captured for the latched route, so
    * an agent waiting for more speech keeps waiting. A capture that ends in a
    * submission stays active server-side until that submission completes.
    */
  private def noteCapture(active: Boolean): Unit =
    val sess = sessionId
    if sess != null then
      rpcCall(
        "captureState",
        js.Dynamic.literal(
          "sessionId" -> sess,
          "threadId"  -> (if utteranceRoute != null then utteranceRoute.existingThreadId.orNull else null),
          "active"    -> active
        )
      ).toFuture.failed.foreach { e =>
        // The backend then cannot hold a waiting agent's wait open for this speech.
        warn(s"captureState failed: ${e.getMessage}")
      }

  private def evidenceToJs(evidence: SpeechDetectorEvidence): js.Dynamic =
    js.Dynamic.literal(
      "classifier"                 -> "silero-v5",
      "frameCount"                 -> evidence.frameCount,
      "speechFrameCount"           -> evidence.speechFrameCount,
      "peakRms"                    -> evidence.peakRms,
      "peakSpeechProbability"      -> evidence.peakSpeechProbability,
      "positiveSpeechThreshold"    -> evidence.positiveSpeechThreshold
    )

  /** One array per measure, a frame per index; judgedAtMs is relative to the
    * capture's start, so the pre-roll's frames are negative.
    */
  private def judgedFramesToJs(frames: Vector[JudgedFrame], captureStartedAt: Double): js.Dynamic =
    def rounded(value: Double, scale: Double) = math.round(value * scale) / scale
    js.Dynamic.literal(
      "speechProbability" -> frames.map(f => rounded(f.speechProbability, 1000)).toJSArray,
      "rms"               -> frames.map(f => rounded(f.rms, 10000)).toJSArray,
      "judgedAtMs"        -> frames.map(f => rounded(f.judgedAt - captureStartedAt, 1)).toJSArray
    )

  private def reportDiscardedCapture(evidence: SpeechDetectorEvidence): Unit =
    val sess = sessionId
    if sess != null then
      rpcCall(
        "reportDiscardedCapture",
        js.Dynamic.literal(
          "sessionId" -> sess,
          "threadId"  -> currentTarget,
          "evidence"  -> evidenceToJs(evidence)
        )
      ).toFuture.failed.foreach(e => warn(s"reportDiscardedCapture failed: ${e.getMessage}"))

  /** A separate recorder exists only for interim previews. Silero owns final
    * utterance audio; this recorder is stopped at each preview point to yield
    * a complete standalone file and then restarted for the next segment.
    */
  private def startPreviewRecorder(): Unit =
    if previewRecorder == null && recordingStream != null then
      try
        val chunks  = js.Array[js.Any]()
        val options =
          if mimeType.nonEmpty then js.Dynamic.literal("mimeType" -> mimeType, "audioBitsPerSecond" -> UploadBitsPerSecond)
          else js.Dynamic.literal("audioBitsPerSecond" -> UploadBitsPerSecond)
        val r = new MediaRecorder(recordingStream, options)
        previewDiscard = false
        val seq = utteranceSeq
        r.ondataavailable = { e =>
          if e.data.size.asInstanceOf[Double] > 0 then { val _ = chunks.push(e.data.asInstanceOf[js.Any]) }
        }
        r.onstop = { _ =>
          if previewRecorder eq r then previewRecorder = null
          if !previewDiscard && chunks.length > 0 then
            val blob = js.Dynamic.newInstance(js.Dynamic.global.Blob)(
              chunks,
              js.Dynamic.literal("type" -> (if mimeType.nonEmpty then mimeType else "audio/webm"))
            )
            if blob.size.asInstanceOf[Double] > 2000 then previewSegment(seq, blob)
            // Keep capturing the rest of the utterance as the next segment.
            if captureActive then startPreviewRecorder()
        }
        r.onerror = { _ => if previewRecorder eq r then previewRecorder = null }
        r.start()
        previewSegmentStart = js.Date.now()
        previewRecorder = r
      catch
        case e: Throwable =>
          debug(s"preview recorder unavailable, disabling previews: ${e.getMessage}")
          previewBackoffUntil = js.Date.now() + 3_600_000

  /** Start the next preview recorder before stopping the current one. Each
    * stopped recorder still yields a complete standalone file, while the brief
    * overlap prevents speech from falling between segments.
    */
  private def rotatePreviewRecorder(): Unit =
    if previewRecorder != null then
      val previous = previewRecorder
      previewRecorder = null
      PreviewSegmentHandoff.replaceBeforeStopping(
        startReplacement = () => startPreviewRecorder(),
        stopPrevious = () => if previous.state != "inactive" then previous.stop()
      )

  private def stopPreviewRecorder(): Unit =
    if previewRecorder != null then
      previewDiscard = true
      if previewRecorder.state != "inactive" then previewRecorder.stop()
      previewRecorder = null

  /** Transcribe one complete preview segment and append it to the interim
    * feedback; never sends to the thread.
    */
  private def previewSegment(seq: Int, blob: js.Dynamic): Unit =
    val sess = sessionId
    val tid  = if utteranceRoute != null then utteranceRoute.existingThreadId.orNull else threadId
    if sess != null then
      previewInFlight = true
      lastPreviewAt = js.Date.now()
      val previewed =
        for
          b64    <- blobToBase64(blob)
          result <- withSessionReregistered(sess, tid) { () =>
                      rpcCall(
                        "previewUtterance",
                        js.Dynamic.literal(
                          "sessionId"           -> sess,
                          "threadId"            -> tid,
                          "mimeType"            -> blob.`type`.asInstanceOf[String],
                          "audioBase64"         -> b64,
                          "precedingTranscript" -> TranscriptionContext.promptFrom(InterimTranscript.wordsSoFar(interimSegments))
                        )
                      ).toFuture
                    }
        yield result
      previewed.onComplete { outcome =>
        previewInFlight = false
        outcome match
          case Success(result) if sessionId == sess && utteranceSeq == seq =>
            previewRateLimitPauseMs = None
            val segment = result.text.asInstanceOf[String]
            interimSegments = interimSegments :+ segment
            interimText = InterimTranscript.render(interimSegments, stillCapturing = captureActive)
            debug(s"interim: $interimText")
            refreshSnapshot()
          case Failure(e) =>
            PreviewBackoff.pauseAfter(transcriptionFailure(e), previewRateLimitPauseMs) match
              case Some(pauseMs) =>
                previewRateLimitPauseMs = Some(pauseMs)
                previewBackoffUntil = js.Date.now() + pauseMs
                debug(s"preview rate limited (pausing previews ${pauseMs / 1000}s): ${e.getMessage}")
              case None =>
                debug(s"preview failed: ${e.getMessage}")
          case _ => ()
      }

  private def transcriptionFailure(e: Throwable): TranscriptionFailure =
    TranscriptionFailure.classify(Option(e.getMessage).getOrElse(""))

  /** A plugin reload wipes the backend's session registry; when a call is
    * rejected for that reason, re-register the session and retry it once.
    */
  private def withSessionReregistered(sess: String, tid: String)(call: () => Future[js.Dynamic]): Future[js.Dynamic] =
    call().recoverWith {
      case e if transcriptionFailure(e) == TranscriptionFailure.SessionForgotten =>
        debug("backend forgot the session; re-registering")
        rpcCall("startSession", js.Dynamic.literal("sessionId" -> sess, "threadId" -> tid, "how" -> "re-register on use"))
          .toFuture
          .flatMap(_ => call())
    }

  private def blobToBase64(blob: js.Dynamic): Future[String] =
    val p      = Promise[String]()
    val reader = js.Dynamic.newInstance(js.Dynamic.global.FileReader)()
    reader.onload = js.Any.fromFunction1 { (_: js.Any) =>
      val dataUrl = reader.result.asInstanceOf[String]
      p.success(dataUrl.substring(dataUrl.indexOf(",") + 1))
    }
    reader.onerror = js.Any.fromFunction1((_: js.Any) => p.failure(new RuntimeException("could not read recording")))
    val _ = reader.readAsDataURL(blob)
    p.future

  /** Records the utterance as compressed audio from capture start; uploads
    * are a tenth the size of the sample recording, which matters on a slow
    * link. Silero's samples remain the fallback when recording is unavailable.
    */
  private def startUtteranceRecorder(): Unit =
    if utteranceRecorder == null && recordingStream != null && mimeType.nonEmpty then
      try
        val chunks   = js.Array[js.Any]()
        val finished = Promise[Option[js.Dynamic]]()
        val r        = new MediaRecorder(recordingStream, js.Dynamic.literal("mimeType" -> mimeType, "audioBitsPerSecond" -> UploadBitsPerSecond))
        r.ondataavailable = { e =>
          if e.data.size.asInstanceOf[Double] > 0 then { val _ = chunks.push(e.data.asInstanceOf[js.Any]) }
        }
        r.onstop = { _ =>
          val blob =
            if chunks.length == 0 then None
            else Some(js.Dynamic.newInstance(js.Dynamic.global.Blob)(chunks, js.Dynamic.literal("type" -> mimeType)))
          val _ = finished.trySuccess(blob)
        }
        r.onerror = { _ => val _ = finished.trySuccess(None) }
        r.start()
        utteranceRecorder = r
        utteranceRecording = finished
      catch
        case e: Throwable => debug(s"utterance recorder unavailable, uploading samples instead: ${e.getMessage}")

  /** Stops the recorder and yields its file, or None when there is nothing usable. */
  private def finishUtteranceRecorder(): Future[Option[js.Dynamic]] =
    val r        = utteranceRecorder
    val finished = utteranceRecording
    utteranceRecorder = null
    utteranceRecording = null
    if r == null then Future.successful(None)
    else
      if r.state != "inactive" then r.stop() else { val _ = finished.trySuccess(None) }
      finished.future

  private def discardUtteranceRecorder(): Unit =
    val r = utteranceRecorder
    utteranceRecorder = null
    utteranceRecording = null
    if r != null && r.state != "inactive" then r.stop()

  private def enqueueUpload(
      blob: js.Dynamic,
      evidence: js.Dynamic,
      judgedFrames: js.Dynamic,
      speechStartAt: Double,
      speechEndAt: Double
  ): Unit =
    val bytes = blob.size.asInstanceOf[Double]
    if sessionId != null && !UploadLimit.fits(bytes) then
      // The backend would refuse it, and retrying would resend it in full.
      val minutes = (evidence.frameCount.asInstanceOf[Double] * SpeechDetector.FrameSeconds / 60).round
      debug(s"utterance of $bytes bytes exceeds the upload limit; not sent")
      notice = s"that recording was too long to send (about $minutes minutes); please say it again in parts"
      replyPause.foreach(pause => settleReplyPause(pause.captureEnded(tooLongToSend = true)))
      update(_.recordingDropped)
    else if sessionId != null then
      val route = if utteranceRoute != null then utteranceRoute else UtteranceRoute.ToThread(threadId)
      val recordingId = js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]
      replyPause = replyPause.map(_.recordingQueued(recordingId))
      update(_.recordingQueued(recordingId, PendingUpload(sessionId, route, blob, evidence, judgedFrames, captureInterrupted, speechStartAt, speechEndAt)))
      uploadNext()

  private def uploadNext(): Unit =
    session.flatMap(_.startNextUpload).foreach { (next, withNextUploading) =>
      session = Some(withNextUploading)
      settle()
      attemptUpload(next, attempt = 1)
    }

  private def attemptUpload(entry: Outbox.Entry[PendingUpload], attempt: Int): Unit =
    val upload = entry.payload
    val sess   = upload.sessionId
    val tid  = upload.route.existingThreadId.orNull
    val submitted =
      for
        b64 <- blobToBase64(upload.blob)
        result <- withSessionReregistered(sess, tid) { () =>
                    val request = js.Dynamic.literal(
                      "sessionId"   -> sess,
                      "recordingId" -> entry.id,
                      "speechStartAt" -> upload.speechStartAt,
                      "speechEndAt"   -> upload.speechEndAt,
                      "mimeType"    -> upload.blob.`type`.asInstanceOf[String],
                      "audioBase64" -> b64,
                      "evidence"    -> upload.evidence,
                      "judgedFrames" -> upload.judgedFrames,
                      "heardContext" -> js.Dynamic.literal(
                        "interrupted" -> upload.interrupted.fold(null: js.Any)(r =>
                          js.Dynamic.literal("threadId" -> r.threadId, "sentence" -> r.sentence, "atScreen" -> r.atScreen)
                        ),
                        "targetReplyUnplayed" -> (tid != null && player.queuedThreads.contains(tid))
                      )
                    )
                    upload.route match
                      case UtteranceRoute.ToThread(id)         => request.updateDynamic("threadId")(id)
                      case UtteranceRoute.NewThread(projectId) => request.updateDynamic("projectId")(projectId)
                    rpcCall("submitUtterance", request).toFuture
                  }
      yield result
    submitted.onComplete {
      case _ if sessionId != sess => ()
      case Success(_) =>
        // Stored: the backend transcribes and delivers it from here, and
        // announces the outcome with an utterance-processed signal.
        if attempt > 1 then notice = null
        update(_.stored(entry.id))
        uploadNext()
      case Failure(e) =>
        val delayMs = RetryBackoff.delayBeforeRetry(attempt)
        debug(s"upload failed (attempt $attempt, retrying in ${delayMs}ms): ${e.getMessage}")
        notice = s"voice message not sent yet, retrying: ${e.getMessage}"
        refreshSnapshot()
        val _ = setTimeout(delayMs.toDouble) { if sessionId == sess then attemptUpload(entry, attempt + 1) }
    }

  /** The backend finished with a recording, possibly one this page did not
    * upload (it was reloaded since, or the recording was retried from the
    * recordings list). Whether it came by signal or by sync, it is acted on
    * once.
    */
  private def applyOutcome(p: js.Dynamic): Unit =
    val recordingId = p.recordingId.asInstanceOf[js.UndefOr[String]].getOrElse("")
    val kind        = p.outcome.asInstanceOf[js.UndefOr[String]].getOrElse("")
    val createdThread = p.createdThreadId.asInstanceOf[js.UndefOr[String | Null]].toOption.flatMap(Option(_))
    val deliveredTo =
      if kind == "sent" then createdThread.orElse(p.threadId.asInstanceOf[js.UndefOr[String]].toOption.filter(_.nonEmpty))
      else None
    session.flatMap(_.outcome(recordingId, deliveredTo)).foreach { next =>
      session = Some(next)
      replyPause.foreach(pause => settleReplyPause(pause.outcome(recordingId, reachedAgent = kind == "sent" || kind == "failed")))
      kind match
        case "sent" =>
          heardText = p.text.asInstanceOf[js.UndefOr[String]].getOrElse("")
          interimText = null
          debug(s"heard: $heardText")
          notice = null
          // A new thread was started for this utterance: it becomes the
          // session's thread and the app opens it.
          createdThread.foreach { created =>
            debug(s"new thread $created started by voice")
            threadId = created
            viewedThread = created
            openThread(created)
          }
        case "set-aside" =>
          val text = p.text.asInstanceOf[js.UndefOr[String]].getOrElse("")
          debug(s"set aside, not in the user's voice: $text")
          notice = s"set aside as not your voice: “$text” (send it anyway from the converse settings)"
        case other =>
          debug(s"recording not delivered ($other)")
          if other == "failed" then
            notice = s"a voice message could not be delivered (${p.error.asInstanceOf[js.UndefOr[String]].getOrElse("")}); " +
              "it is kept in the recent recordings, where it can be retried"
          // Asked only when the same words could get through on another try.
          if p.sayAgain.asInstanceOf[js.UndefOr[Boolean]].getOrElse(true) then
            val _ = cues.play(SoundCue.SayAgain)
      settle()
    }

  private def settleReplyPause(next: Either[ReplyPauseEnd, ReplyPause]): Unit =
    next match
      case Right(pause) => replyPause = Some(pause)
      case Left(ReplyPauseEnd.Resume) =>
        debug("the speech came to nothing: resuming playback")
        replyPause = None
        player.resume()
      case Left(ReplyPauseEnd.Stop) =>
        debug("barge-in: stopping playback")
        replyPause = None
        player.stop()

  /** Brings the session in step with the backend's records: how its unsettled
    * recordings ended, and which threads still owe it a reply.
    */
  private def syncWithBackend(): Unit =
    session.filter(_ => !syncInFlight).foreach { running =>
      syncInFlight = true
      val sess    = sessionId
      val asOf    = running.awaitingVersion
      rpcCall("sessionSync", js.Dynamic.literal("sessionId" -> sess, "recordingIds" -> running.outbox.unsettled.toJSArray))
        .toFuture
        .onComplete { result =>
          syncInFlight = false
          result match
            case Success(answer) if sessionId == sess =>
              answer.outcomes.asInstanceOf[js.Array[js.Dynamic]].foreach(applyOutcome)
              val owed = answer.awaiting.asInstanceOf[js.Array[String]].toSet
              update(_.backendAwaiting(owed, asOf))
            case Success(_) => ()
            case Failure(e) => debug(s"sessionSync failed: ${e.getMessage}")
        }
    }

  // ---------------------------------------------------------------- signals

  def handleSignal(payload: js.Any): Unit =
    val p    = payload.asInstanceOf[js.Dynamic]
    val sess = p.sessionId.asInstanceOf[js.UndefOr[String]].getOrElse(null)
    if p.`type`.asInstanceOf[js.UndefOr[String]].contains("backend-started") then backendStarted(p)
    else if sessionId != null && sess == sessionId then
      // Every mounted converse component forwards every signal; dedup by event id.
      val eventId = p.eventId.asInstanceOf[js.UndefOr[String]].getOrElse(null)
      if eventId == null || eventId != lastEventId then
        lastEventId = eventId
        val signalThread = p.threadId.asInstanceOf[js.UndefOr[String]].getOrElse("")
        p.`type`.asInstanceOf[js.UndefOr[String]].getOrElse("") match
          case "speak" =>
            // A message the agent finished; its turn may go on.
            val text = p.text.asInstanceOf[js.UndefOr[String]].getOrElse("")
            debug(s"speak signal (${text.length} chars)")
            val itemId = p.itemId.asInstanceOf[js.UndefOr[String]].getOrElse(null)
            if text.trim.nonEmpty then speakText(text, signalThread, itemId)
          case "utterance-processed" =>
            applyOutcome(p)
          case "status" =>
            // Backend progress, such as a managed service starting; a status
            // without text means that work has finished.
            progressText = p.text.asInstanceOf[js.UndefOr[String]].filter(_.nonEmpty).orNull
            refreshSnapshot()
          case "turn-ended" =>
            // The agent's turn ended with the user's messages answered. Its
            // messages were sent to be spoken before this, so a reply still
            // playing goes on from waiting to speaking without passing
            // through listening.
            update(_.replyCame(signalThread))
            playReplyFinishedCueIfDone()
          case "agent-failed" =>
            notice = p.error.asInstanceOf[js.UndefOr[String]].getOrElse("the agent failed")
            replyFinishedCueOwed -= signalThread
            update(_.replyCame(signalThread))
          case "activity" =>
            val next = AgentActivity.fromSignalName(p.activity.asInstanceOf[js.UndefOr[String]].getOrElse(""))
            update(_.turnActivityNow(next))
          case "awaiting-speech-begin" =>
            update(_.awaitingSpeechNow(true))
            val _ = cues.play(SoundCue.AwaitingSpeech)
          case "awaiting-speech-end" =>
            update(_.awaitingSpeechNow(false))
          case "revoked" =>
            // Another tab/session took over; tear down without racing it.
            debug("session revoked by another window")
            stopInternal(VoiceSessionRestore.SessionEnd.TakenOverByAnotherWindow)
            turnOff(VoiceSessionRestore.SessionEnd.TakenOverByAnotherWindow)
          case _ => ()

  /** A reloaded backend has forgotten every session; this page was not
    * reloaded with it, so it registers its session again at once rather than
    * at its next upload, or replies would go unread until then.
    */
  private def backendStarted(p: js.Dynamic): Unit =
    val eventId = p.eventId.asInstanceOf[js.UndefOr[String]].getOrElse(null)
    if eventId != lastBackendStart && sessionId != null then
      lastBackendStart = eventId
      val sess = sessionId
      rpcCall("startSession", js.Dynamic.literal("sessionId" -> sess, "threadId" -> threadId, "how" -> "backend restarted"))
        .toFuture
        .failed
        .foreach(e => warn(s"re-registering after the backend restarted failed: ${e.getMessage}"))

  // --------------------------------------------------------------- playback

  /** Speak message text without starting or advancing a voice session.
    * `message` is the timeline row of the message on the page, or null.
    */
  def replay(text: String, sourceThread: String, message: String): Future[Unit] =
    if Speech.splitSpeechChunks(text).isEmpty then Future.unit
    else
      ensureAudioContext()
      player.play(text, sourceThread, message).map(_ => ())

  // Threads whose messages were spoken in full since the reply-finished cue
  // last played for them: the cue marks the end of a turn's reply, not of each
  // message in it.
  private var replyFinishedCueOwed = Set.empty[String]

  /** Plays the reply-finished cue once nothing is playing, if a thread whose
    * messages were spoken no longer owes a reply.
    */
  private def playReplyFinishedCueIfDone(): Unit =
    session.filter(_ => !player.isSpeaking).foreach { running =>
      val finished = replyFinishedCueOwed.filterNot(running.awaitingReplies.contains)
      if finished.nonEmpty then
        replyFinishedCueOwed --= finished
        val _ = cues.play(SoundCue.ReplyFinished)
    }

  private def speakText(text: String, sourceThread: String, message: String): Unit =
    if player.isHeld then debug("reply held until the current utterance is stored")
    player.enqueue(text, sourceThread, message).onComplete {
      case Success(completed) =>
        if completed then replyFinishedCueOwed += sourceThread else replyFinishedCueOwed -= sourceThread
        playReplyFinishedCueIfDone()
      case Failure(e) =>
        debug(s"speech failed: ${e.getMessage}")
        notice = s"speech failed: ${e.getMessage}"
        refreshSnapshot()
    }

@JSExportTopLevel("createController")
def createController(deps: js.Dynamic): js.Dynamic =
  val rpcCallWithOptions = deps.rpcCall.asInstanceOf[js.Function3[String, js.Any, js.Any, js.Promise[js.Dynamic]]]
  val ctl = new Controller(
    deps.rpcCall.asInstanceOf[js.Function2[String, js.Any, js.Promise[js.Dynamic]]],
    (method: String, input: js.Any) => rpcCallWithOptions(method, input, js.Dynamic.literal("keepalive" -> true)),
    deps.createMicVad.asInstanceOf[js.Function1[js.Dynamic, js.Promise[js.Dynamic]]],
    deps.encodeWav.asInstanceOf[js.Function1[Float32Array, js.Any]]
  )
  js.Dynamic.literal(
    "start"       -> js.Any.fromFunction2((threadId: String, opts: js.Dynamic) => ctl.start(threadId, opts)),
    "startViewed" -> js.Any.fromFunction0(() => ctl.startViewed()),
    "stop"        -> js.Any.fromFunction0(() => ctl.stop()),
    "togglePause" -> js.Any.fromFunction0(() => ctl.togglePause()),
    "skipBack"    -> js.Any.fromFunction0(() => ctl.moveInReply(ReplyMove.Back)),
    "skipForward" -> js.Any.fromFunction0(() => ctl.moveInReply(ReplyMove.Forward)),
    "skipReply"   -> js.Any.fromFunction0(() => ctl.moveInReply(ReplyMove.NextReply)),
    "teardown"    -> js.Any.fromFunction0(() => ctl.teardown()),
    "previewCue"  -> js.Any.fromFunction1((settingKey: String) => ctl.previewCue(settingKey)),
    "auditionCue" -> js.Any.fromFunction2((settingKey: String, config: js.Dynamic) => ctl.auditionCue(settingKey, config)),
    "stopAudition" -> js.Any.fromFunction0(() => ctl.stopAudition()),
    "soundCues" -> SoundCue.values.map { cue =>
      js.Dynamic.literal("key" -> cue.settingKey, "label" -> cue.label, "repeating" -> cue.defaultRepeat.isDefined)
    }.toJSArray,
    "resumeInterruptedSession" -> js.Any.fromFunction0(() => ctl.resumeInterruptedSession()),
    "configure"   -> js.Any.fromFunction1((opts: js.Dynamic) => ctl.configure(opts)),
    "replay" -> js.Any.fromFunction3((text: String, threadId: String, message: js.UndefOr[String]) =>
      ctl.replay(text, threadId, message.getOrElse(null)).toJSPromise
    ),
    "findShownSentence" -> js.Any.fromFunction3((page: String, sentence: String, from: Int) =>
      ShownSentence.find(page, sentence, from).fold(null: js.Any)((start, end) => js.Array(start, end))
    ),
    "handleSignal" -> js.Any.fromFunction1((p: js.Any) => ctl.handleSignal(p)),
    "noteViewed" -> js.Any.fromFunction1((tid: String) => ctl.noteViewed(tid)),
    "setThreadDisplayNames" -> js.Any.fromFunction1(
      (namesByThreadId: js.Dictionary[String]) => ctl.setThreadDisplayNames(namesByThreadId)
    ),
    "setProjectDisplayNames" -> js.Any.fromFunction1(
      (namesByProjectId: js.Dictionary[String]) => ctl.setProjectDisplayNames(namesByProjectId)
    ),
    "noteComposeSurface"  -> js.Any.fromFunction1((projectId: String | Null) => ctl.noteComposeSurface(projectId)),
    "leaveComposeSurface" -> js.Any.fromFunction0(() => ctl.leaveComposeSurface()),
    "setNavigateToThread" -> js.Any.fromFunction1(
      (navigate: js.Function1[String, Unit]) => ctl.setNavigateToThread(navigate)
    ),
    "subscribe"    -> js.Any.fromFunction1((cb: js.Function0[Unit]) => ctl.subscribe(cb)),
    "getSnapshot"  -> js.Any.fromFunction0(() => ctl.getSnapshot())
  )
