package billingcore

/** What was sent before for one Zoho project and task on one day: the time recorded, and the minutes billed for it. */
final case class SentThatDay(exactMs: Long, minutes: Long)

object SentThatDay:
  val nothing: SentThatDay = SentThatDay(0, 0)

/** One time entry as Zoho Books logs it: a thread's time on one day under its project and task. */
object ZohoEntries:
  /** Zoho caps `notes` at 500 characters. */
  val NotesMaxLength = 500

  /** Rounds a duration up to the next multiple of `incrementMinutes`; a zero duration stays zero. */
  def roundedUp(exactMs: Long, incrementMinutes: Int): Long =
    require(incrementMinutes >= 1, "billing increment must be at least one minute")
    if exactMs <= 0 then 0
    else
      val minutes = (exactMs + 59_999) / 60_000
      ((minutes + incrementMinutes - 1) / incrementMinutes) * incrementMinutes

  /** The minutes to bill for `exactMs` more of a day's time for a project and task. The day's whole time is rounded up
    * once, however many sends it goes out in: what `before` already bills of that is not billed again, so this can be
    * zero.
    */
  def billedMinutes(exactMs: Long, before: SentThatDay, incrementMinutes: Int): Long =
    math.max(0, roundedUp(before.exactMs + exactMs, incrementMinutes) - before.minutes)

  def logTime(minutes: Long): String = f"${minutes / 60}%02d:${minutes % 60}%02d"

  def notes(threadTitle: String): String =
    val trimmed = threadTitle.trim
    if trimmed.length <= NotesMaxLength then trimmed else trimmed.take(NotesMaxLength - 1) + "…"
