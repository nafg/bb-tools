package billingcore

class OverlapAreaTest extends munit.FunSuite:
  private val min = 60_000L

  test("shared stretches close together are one area; a long quiet gap starts another"):
    val spans = Seq((0L, 1 * min), (3 * min, 4 * min), (20 * min, 21 * min), (2 * min, 10 * min))
    assertEquals(OverlapArea.group(spans)(_._1, _._2).map(_.length), Vector(3, 1))

  test("rows are cut at every cut inside the span, none empty"):
    assertEquals(OverlapArea.rows(0, 10, Seq(5, 5, 0, 12, 3)), Vector((0L, 3L), (3L, 5L), (5L, 10L)))

  test("a longer row is drawn taller, up to a limit"):
    val hs = Seq(1_000L, 15_000L, 60_000L, 600_000L, 36_000_000L).map(OverlapArea.heightPx)
    assertEquals(hs, hs.sorted)
    assertEquals(OverlapArea.heightPx(36_000_000L), OverlapArea.heightPx(360_000_000L))
