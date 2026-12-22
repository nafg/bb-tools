package threadsummariescore

/** A stretch of work as its invoice line says it, and the time it took. */
final case class WorkedStretch(line: String, ms: Long):
  def underAMinute: Boolean = ms < 60_000
