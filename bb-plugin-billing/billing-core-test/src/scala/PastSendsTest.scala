package billingcore

import PastSends.{Billed, Corrected, Past}

class PastSendsTest extends munit.FunSuite:
  private val Day                                  = "1970-01-01"
  private object cal extends Calendar:
    private val DayMs             = 24 * 3600_000L
    def dayOf(ms: Long)           = if ms < DayMs then Day else "1970-01-02"
    def dayStart(ms: Long)        = ms / DayMs * DayMs
    def nextDayStart(ms: Long)    = dayStart(ms) + DayMs
    def startOfDay(day: String)   = if day == Day then 0L else DayMs
  private def at(minutes: Int): Long               = minutes * 60_000L
  private def span(from: Int, to: Int)             = Span("a", at(from), at(to))
  private def shared(from: Int, to: Int)           = BlockKey(Day, at(from), at(to), Set("a", "b"))
  private def billed(minutes: Int)                 = Map(Day -> Billed(minutes, Some(at(minutes))))
  private val Sent                                 = 1_000_000_000L
  private val whole                                = Vector(span(0, 10))
  private def corrected(billed: Map[String, Billed], decisions: (Decision, Long)*) =
    PastSends.corrected(Past(Sent, whole, billed), decisions, cal)

  test("time decided for another thread before a send, and not billed by it, is no longer the send's"):
    assertEquals(
      corrected(billed(6), Decision(shared(2, 6), Some(Allocation.WholeTo("b"))) -> (Sent - 1)),
      Vector(Corrected(Day, Vector(span(0, 2), span(6, 10)), certain = true))
    )

  test("time that was billed stays the send's, whatever the decisions say, so that no one is billed for it again"):
    assertEquals(
      corrected(billed(10), Decision(shared(2, 6), Some(Allocation.WholeTo("b"))) -> (Sent - 1)),
      Vector(Corrected(Day, whole, certain = false))
    )

  test("a decision made after a send, or another one that gave the thread the time, takes nothing from the send"):
    val toB = Decision(shared(2, 6), Some(Allocation.WholeTo("b")))
    assertEquals(corrected(billed(6), toB -> (Sent + 1)), Vector(Corrected(Day, whole, certain = true)))
    assertEquals(
      corrected(billed(6), toB -> (Sent - 1), Decision(shared(2, 8), Some(Allocation.WholeTo("a"))) -> (Sent - 2)),
      Vector(Corrected(Day, whole, certain = true))
    )
