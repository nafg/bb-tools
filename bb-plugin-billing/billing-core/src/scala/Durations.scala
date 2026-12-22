package billingcore

object Durations:
  /** `1h 05m`, `12m`, `0m`: to the nearest minute, for display. */
  def hoursMinutes(ms: Long): String =
    val minutes = math.round(ms / 60_000.0)
    if minutes >= 60 then f"${minutes / 60}h ${minutes % 60}%02dm" else s"${minutes}m"

  /** `45s` when it would round to under a minute, else as [[hoursMinutes]]: for spans that may be too short for whole
    * minutes to tell apart from none.
    */
  def short(ms: Long): String = if ms < 59_500 then s"${math.round(ms / 1000.0)}s" else hoursMinutes(ms)

  /** To the second below an hour (`3m 49s`), for lengths that must add up; as [[short]] from there on. */
  def toTheSecond(ms: Long): String =
    val seconds = math.round(ms / 1000.0)
    if seconds < 60 then s"${seconds}s"
    else if seconds >= 3600 then short(ms)
    else if seconds % 60 == 0 then s"${seconds / 60}m"
    else s"${seconds / 60}m ${seconds % 60}s"
