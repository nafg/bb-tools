package conversecore

import HeardTime.Stretch

class HeardTimeTest extends munit.FunSuite:
  private val DayMs = 86_400_000.0

  /** Samples `sounding` every half second from `from` to `to`. */
  private def sampled(heard: HeardTime, from: Double, to: Double, sounding: Boolean): HeardTime =
    Iterator.iterate(from)(_ + HeardTime.SampleEveryMs).takeWhile(_ <= to).foldLeft(heard)(_.sample(_, sounding))

  test("a reply that plays through is one stretch"):
    assertEquals(sampled(HeardTime.start, 0, 10_000, sounding = true).sample(10_200, false).stretches, Vector(Stretch(0, 10_200)))

  test("days the page was suspended mid-reply are not heard"):
    val heard = sampled(HeardTime.start, 0, 10_000, sounding = true).sample(5 * DayMs, true)
    assertEquals(heard.stretches, Vector(Stretch(0, 10_000)))
    assertEquals(heard.sample(5 * DayMs + 500, false).stretches, Vector(Stretch(0, 10_000), Stretch(5 * DayMs, 5 * DayMs + 500)))

  test("an hour a running page spent with the reply silent is not heard"):
    val heard = sampled(HeardTime.start, 0, 10_000, sounding = true)
    assertEquals(sampled(heard, 10_500, 3_600_000, sounding = false).stretches, Vector(Stretch(0, 10_500)))

  test("the pause between sentences does not split a stretch"):
    val heard = sampled(sampled(HeardTime.start, 0, 5_000, sounding = true), 5_500, 6_000, sounding = false)
    assertEquals(sampled(heard, 6_500, 9_000, sounding = true).stretches, Vector(Stretch(0, 9_000)))

  test("a reply that never sounded was not heard"):
    assertEquals(sampled(HeardTime.start, 0, 10_000, sounding = false).stretches, Vector.empty)
