package conversecore

/** How fast a voice speaks, as a multiple of its natural pace. */
object SpeechSpeed:
  val Natural = 1.0
  val Min     = TimeStretch.MinSpeed
  val Max     = TimeStretch.MaxSpeed

  /** The response header of speech audio from a provider that could not speak
    * at the speed asked for: the speed to play it at, keeping its pitch.
    */
  val PlaySpeedHeader = "x-converse-play-speed"

  /** `speed` within [[Min]] and [[Max]], rounded to hundredths. */
  def within(speed: Double): Double = math.round(speed.max(Min).min(Max) * 100) / 100.0

  /** The speed a request asks for: `speed` itself, or the current speed
    * changed `by` that much; None when it asks for neither or both, or a value
    * that is not a number.
    */
  def requested(current: Double, speed: Option[Double], by: Option[Double]): Option[Double] =
    (speed, by) match
      case (Some(s), None) if !s.isNaN => Some(within(s))
      case (None, Some(b)) if !b.isNaN => Some(within(current + b))
      case _                           => None
