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

  /** An entry about to be sent: the Zoho project, task and day it goes to (`slot`), its time, and what had been sent
    * there when that was last read.
    */
  final case class Outgoing[Slot](slot: Slot, exactMs: Long, before: SentThatDay)

  /** The minutes to bill for each of `entries` when they are sent in this order. Those read at different times agree:
    * one read after some of the others went out has them in its `before`, and they are not counted twice.
    */
  def billedInTurn[Slot](entries: Seq[Outgoing[Slot]], incrementMinutes: Int): Vector[Long] =
    entries.foldLeft((Vector.empty[Long], Map.empty[Slot, SentThatDay])) { case ((billed, sentTo), e) =>
      val sent    = sentTo.get(e.slot).filter(_.exactMs >= e.before.exactMs).getOrElse(e.before)
      val minutes = billedMinutes(e.exactMs, sent, incrementMinutes)
      (billed :+ minutes, sentTo.updated(e.slot, SentThatDay(sent.exactMs + e.exactMs, sent.minutes + minutes)))
    }._1

  def logTime(minutes: Long): String = f"${minutes / 60}%02d:${minutes % 60}%02d"

  /** The minutes of a time Zoho lists as [[logTime]] writes it, 0 when it is not one. */
  def minutesOf(logTime: String): Long =
    logTime.split(':') match
      case Array(h, m) => h.toLongOption.getOrElse(0L) * 60 + m.toLongOption.getOrElse(0L)
      case _           => 0L

  /** A day's stretch lines as one paragraph of notes, each line a sentence of its own. */
  def joinLines(lines: Seq[String]): String =
    lines.map(_.trim).filter(_.nonEmpty).map(l => if ".!?…".contains(l.last) then l else l + ".").mkString(" ")

  /** Notes as Zoho takes them, at most [[NotesMaxLength]] characters. Longer notes end with the last whole sentence that
    * fits, or, when that would drop more than half of what fits, with the last whole word and "…".
    */
  def notes(text: String): String =
    val trimmed = text.trim
    if trimmed.length <= NotesMaxLength then trimmed
    else
      val fits     = trimmed.take(NotesMaxLength)
      val sentence = Seq(". ", "! ", "? ").map(fits.lastIndexOf).max
      if sentence >= NotesMaxLength / 2 then fits.take(sentence + 1)
      else
        val upToWord = fits.take(NotesMaxLength - 1)
        val word     = upToWord.lastIndexOf(' ')
        (if word > 0 then upToWord.take(word) else upToWord) + "…"
