package billingcore

import munit.FunSuite

class DurationsTest extends FunSuite:
  test("a length reads to the nearest minute, not cut down to the minute"):
    assertEquals(Durations.hoursMinutes(5 * 60_000 + 50_000), "6m")
    assertEquals(Durations.hoursMinutes(5 * 60_000 + 20_000), "5m")
    assertEquals(Durations.hoursMinutes(64 * 60_000 + 40_000), "1h 05m")

  test("a length too short for whole minutes reads in seconds"):
    assertEquals(Durations.short(40_400), "40s")
    assertEquals(Durations.short(59_400), "59s")
    assertEquals(Durations.short(59_600), "1m")
    assertEquals(Durations.short(6 * 60_000 - 1), "6m")

  test("a length that must add up reads to the second below an hour"):
    assertEquals(
      Vector(4_625L, 59_600L, 229_000L, 240_000L, 3_600_000L).map(Durations.toTheSecond),
      Vector("5s", "1m", "3m 49s", "4m", Durations.short(3_600_000L))
    )
