package billing

import billingcore.{Calendar, CivilDate}

import scala.collection.mutable
import scala.scalajs.js

/** Local days of an IANA zone, through Node's Intl. Daylight-saving shifts are handled by re-checking the computed
  * midnight against the zone's own reading of it.
  */
final class IntlCalendar private (val timeZone: String) extends Calendar:
  private val format = js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(
    "en-US",
    js.Dynamic.literal(
      "timeZone"  -> timeZone,
      "hourCycle" -> "h23",
      "year"      -> "numeric",
      "month"     -> "2-digit",
      "day"       -> "2-digit",
      "hour"      -> "2-digit",
      "minute"    -> "2-digit",
      "second"    -> "2-digit"
    )
  )

  /** The zone's reading of `epochMs`: its date and the seconds since that date's midnight. */
  private def local(epochMs: Long): (CivilDate, Long) =
    val parts = format
      .formatToParts(new js.Date(epochMs.toDouble))
      .asInstanceOf[js.Array[js.Dynamic]]
      .map(part => part.`type`.asInstanceOf[String] -> part.value.asInstanceOf[String])
      .toMap
    val hour  = parts("hour").toInt % 24 // some engines print midnight as "24"
    (
      CivilDate(parts("year").toInt, parts("month").toInt, parts("day").toInt),
      hour * 3600L + parts("minute").toLong * 60 + parts("second").toLong
    )

  /** `epochMs` as the zone would stamp it on a clock with no zone: date plus time of day, in ms. */
  private def wallClockMs(epochMs: Long): Long =
    val (date, seconds) = local(epochMs)
    date.epochDay * Calendar.DayMs + seconds * 1000 + Math.floorMod(epochMs, 1000L)

  /** A local day, `[start, next)`. */
  private final case class Day(iso: String, start: Long, next: Long)

  /** The local days looked up so far, by each day of UTC they were found from: asking Intl is slow, and the recording is
    * cut at midnight thousands of times over the same few months.
    */
  private val days = mutable.Map.empty[Long, List[Day]]

  private def dayHolding(epochMs: Long): Day =
    val utcDay = Math.floorDiv(epochMs, Calendar.DayMs)
    val known  = days.getOrElse(utcDay, Nil)
    known.find(d => d.start <= epochMs && epochMs < d.next).getOrElse {
      val date = local(epochMs)._1
      val day  = Day(date.iso, startOf(date), startOf(date.plusDays(1)))
      days.update(utcDay, day :: known)
      day
    }

  def dayOf(epochMs: Long): String = dayHolding(epochMs).iso

  def startOfDay(day: String): Long = startOf(CivilDate.parse(day))

  private def startOf(date: CivilDate): Long =
    val wall   = date.epochDay * Calendar.DayMs
    val first  = wall - (wallClockMs(wall) - wall)
    val offset = wallClockMs(first) - first
    val second = wall - offset
    if wallClockMs(second) == wall then second else first

  def dayStart(epochMs: Long): Long     = dayHolding(epochMs).start
  def nextDayStart(epochMs: Long): Long = dayHolding(epochMs).next

object IntlCalendar:
  private val ofZone = mutable.Map.empty[String, IntlCalendar]

  /** The zone's calendar: one instance, so that every reader shares the days it knows. */
  def of(timeZone: String): IntlCalendar = ofZone.getOrElseUpdate(timeZone, new IntlCalendar(timeZone))

  /** The zone the server process runs in. */
  def serverZone: String =
    js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)().resolvedOptions().timeZone.asInstanceOf[String]
