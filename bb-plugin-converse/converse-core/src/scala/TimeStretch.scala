package conversecore

/** Changes how fast audio plays without changing its pitch, as it arrives in
  * pieces, by waveform-similarity overlap-add (WSOLA): frames of the input are
  * laid down half a frame apart in the output, each taken from about where the
  * speed puts it, at the offset that best continues the frame before it. What
  * it produces does not depend on how the input was divided into pieces.
  *
  * Every channel is cut at the offsets the first channel's waveform decides,
  * so the channels stay in step.
  */
final class TimeStretch private (
    speed: Double,
    frameLength: Int,
    /** How far from where the speed puts it a frame may be taken. */
    tolerance: Int,
    /** Input still needed for output to come, one array per channel. */
    kept: IArray[IArray[Float]],
    /** The input index of each channel's `kept(0)`. */
    keptStart: Long,
    /** The index of the next frame. */
    nextFrame: Long,
    /** Where the previous frame was taken from in the input, if one was. */
    previousStart: Option[Long],
    /** The previous frame's second half, faded out, still to be added to the
      * next frame's first half; one array per channel.
      */
    overlap: IArray[IArray[Float]]
):
  import TimeStretch.window

  private val hop = frameLength / 2

  /** The stretch with `input` taken in (one array per channel), and the
    * output it completed.
    */
  def feed(input: IArray[IArray[Float]]): (TimeStretch, IArray[IArray[Float]]) =
    if speed == 1.0 then (this, input)
    else run(kept.zip(input).map(_ ++ _), ended = false)

  /** The rest of the output, taking the input to have ended. */
  def finish: IArray[IArray[Float]] =
    if speed == 1.0 then kept else run(kept, ended = true)._2

  private def nominalStart(frame: Long): Long = math.round(frame * hop * speed)

  private def run(all: IArray[IArray[Float]], ended: Boolean): (TimeStretch, IArray[IArray[Float]]) =
    val available = keptStart + all.headOption.fold(0)(_.length)
    def sample(channel: Int, at: Long): Float =
      val i = at - keptStart
      if at >= 0 && i < all(channel).length then all(channel)(i.toInt) else 0f
    // A frame is laid down once every input it could be taken from, or must
    // resemble, has arrived; once the input has ended, every frame that starts
    // inside it is.
    def ready(frame: Long, previous: Option[Long]): Boolean =
      if ended then nominalStart(frame) < available
      else
        val reach = nominalStart(frame) + tolerance + frameLength
        reach <= available && previous.forall(_ + hop + frameLength <= available)

    val channels = all.length
    val output   = Array.fill(channels)(Array.newBuilder[Float])
    var frame    = nextFrame
    var previous = previousStart
    val fading   = Array.tabulate(channels)(c => IArray.genericWrapArray(overlap(c)).toArray)
    while ready(frame, previous) do
      val start = previous.fold(0L)(p => bestStart(nominalStart(frame), p + hop, sample(0, _)))
      for channel <- 0 until channels do
        val samples = Array.tabulate(frameLength)(i => sample(channel, start + i))
        // The first frame comes in at full volume; each later one fades in as
        // the one before it fades out, and the two always add up to one.
        val firstHalf =
          if previous.isEmpty then samples.take(hop)
          else Array.tabulate(hop)(i => fading(channel)(i) + window(frameLength, i) * samples(i))
        output(channel) ++= firstHalf
        fading(channel) = Array.tabulate(hop)(i => window(frameLength, hop + i) * samples(hop + i))
      previous = Some(start)
      frame += 1

    val produced = output.map(_.result())
    if ended then
      // With the last frame's fading half, cut so the whole output has the
      // length the speed gives the whole input.
      val remaining = (math.round(available / speed) - nextFrame * hop).max(0).toInt
      (this, IArray.tabulate(channels)(c => IArray.from((produced(c) ++ fading(c)).take(remaining))))
    else
      // Input before the earliest any later frame can be taken from, or must
      // resemble, is no longer needed.
      val needed = (nominalStart(frame) - tolerance).min(previous.fold(Long.MaxValue)(_ + hop)).max(keptStart)
      val drop   = (needed - keptStart).min(available - keptStart).toInt
      (
        new TimeStretch(
          speed,
          frameLength,
          tolerance,
          all.map(_.drop(drop)),
          keptStart + drop,
          frame,
          previous,
          IArray.from(fading.map(IArray.from(_)))
        ),
        IArray.from(produced.map(IArray.from(_)))
      )

  /** Of the starts within `tolerance` of `nominal`, the one whose first half
    * best matches the input from `target` on: the most correlated once
    * loudness is set aside. Every [[CoarseStep]]th start is scored on every
    * [[CoarseStep]]th sample, and the starts around the best of those on
    * every sample, which costs about a tenth of scoring them all.
    */
  private def bestStart(nominal: Long, target: Long, sample: Long => Float): Long =
    import TimeStretch.CoarseStep
    val first     = (nominal - tolerance).max(0)
    val last      = nominal + tolerance
    val reference = Array.tabulate(hop)(i => sample(target + i))
    val region    = Array.tabulate((last - first).toInt + hop)(i => sample(first + i))
    def score(offset: Int, step: Int): Double =
      var dot    = 0.0
      var energy = 0.0
      var i      = 0
      while i < hop do
        val s = region(offset + i)
        dot += s * reference(i)
        energy += s * s
        i += step
      if energy == 0 then 0.0 else dot / math.sqrt(energy)
    def best(offsets: Range, step: Int): Int = offsets.maxBy(score(_, step))
    val span   = (last - first).toInt
    val coarse = best(0 to span by CoarseStep, CoarseStep)
    first + best((coarse - CoarseStep + 1).max(0) to (coarse + CoarseStep - 1).min(span), 1)

object TimeStretch:
  /** The slowest and fastest speeds it takes. */
  val MinSpeed = 0.5
  val MaxSpeed = 2.0

  /** The spacing of starts, and of samples, in the first, coarse search for
    * where to take a frame from.
    */
  private val CoarseStep = 4

  /** A stretch of `channels` channels of audio at `sampleRate` to play at
    * `speed` times its natural pace, which is kept within [[MinSpeed]] and
    * [[MaxSpeed]].
    */
  def apply(speed: Double, sampleRate: Int, channels: Int): TimeStretch =
    // Frames of 30 ms hold a few pitch periods of a voice; a frame may move
    // 12 ms, more than the longest such period, to line up with the last.
    val frameLength = 2 * math.round(sampleRate * 0.015).toInt
    new TimeStretch(
      speed.max(MinSpeed).min(MaxSpeed),
      frameLength,
      math.round(sampleRate * 0.012).toInt,
      IArray.fill(channels)(IArray.empty),
      0,
      0,
      None,
      IArray.fill(channels)(IArray.fill(frameLength / 2)(0f))
    )

  /** A periodic Hann window: its halves, overlapped, add up to one. */
  private def window(length: Int, i: Int): Float =
    (0.5 - 0.5 * math.cos(2 * math.Pi * i / length)).toFloat
