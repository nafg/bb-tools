package billingcore

import munit.FunSuite

class IntervalsTest extends FunSuite:
  private def sent(spans: Span*) = Coverage.of(spans)

  test("time sent for one thread is no other thread's"):
    // a's 10:00-10:10 was sent; b was there from 10:05 to 10:15.
    val intervals = Seq(Interval("a", 0, 600), Interval("b", 300, 900))
    assertEquals(
      Intervals.withoutSentElsewhere(intervals, sent(Span("a", 0, 600))),
      Vector(Interval("a", 0, 600), Interval("b", 600, 900))
    )

  test("only the sent part is taken: the rest stays to be decided"):
    val intervals = Seq(Interval("a", 0, 600), Interval("b", 0, 600))
    assertEquals(
      Intervals.withoutSentElsewhere(intervals, sent(Span("a", 200, 300))),
      Vector(Interval("a", 0, 600), Interval("b", 0, 200), Interval("b", 300, 600))
    )

  test("where both threads were sent for the same time, as shares of a split, each keeps it"):
    val intervals = Seq(Interval("a", 0, 600), Interval("b", 0, 600))
    assertEquals(
      Intervals.withoutSentElsewhere(intervals, sent(Span("a", 0, 600), Span("b", 0, 600))),
      Vector(Interval("a", 0, 600), Interval("b", 0, 600))
    )

  test("sent time reaching in from before the interval, and several sent ranges, are all taken"):
    val intervals = Seq(Interval("b", 100, 1000))
    assertEquals(
      Intervals.withoutSentElsewhere(intervals, sent(Span("a", 0, 200), Span("c", 400, 500), Span("a", 900, 2000))),
      Vector(Interval("b", 200, 400), Interval("b", 500, 900))
    )
