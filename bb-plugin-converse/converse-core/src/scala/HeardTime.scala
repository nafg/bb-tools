package conversecore

/** When a reply was audibly playing, learned by sampling whether its audio is
  * sounding. The time between two samples counts as heard if the audio was
  * sounding at the first of them, and they are close enough together that the
  * page was running in between. Times are epoch milliseconds.
  *
  * `stretches` are the spans heard, oldest first.
  */
final case class HeardTime private (stretches: Vector[HeardTime.Stretch], last: Option[HeardTime.Sample]):
  import HeardTime.*

  def sample(at: Double, sounding: Boolean): HeardTime =
    val heard = last match
      case Some(Sample(since, true)) if at > since && at - since <= MaxSampleGapMs =>
        stretches.lastOption match
          case Some(stretch) if since - stretch.end <= MaxPauseMs => stretches.init :+ stretch.copy(end = at)
          case _                                                  => stretches :+ Stretch(since, at)
      case _ => stretches
    HeardTime(heard, Some(Sample(at, sounding)))

object HeardTime:
  final case class Stretch(start: Double, end: Double)
  private[conversecore] final case class Sample(at: Double, sounding: Boolean)

  val start: HeardTime = HeardTime(Vector.empty, None)

  /** How often to sample. A browser may hold a background tab's timers to one
    * a second.
    */
  val SampleEveryMs = 500.0

  /** Samples further apart than this mean the page was not running. */
  private[conversecore] val MaxSampleGapMs = 5_000.0

  /** A silence up to this long, as between sentences, is part of the stretch
    * around it.
    */
  private[conversecore] val MaxPauseMs = 2_000.0
