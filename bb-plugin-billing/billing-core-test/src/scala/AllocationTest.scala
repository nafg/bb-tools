package billingcore

class AllocationTest extends munit.FunSuite:
  private val block = OverlapBlock("2026-10-19", 0, 600_000, Set("a", "b"))

  test("a split gives all that its amounts leave to the one named for the rest, or to nobody when that is said"):
    assertEquals(Allocation.split(100, Map("a" -> 40), rest = Some("b")), Right(Allocation.Portions(Map("a" -> 40, "b" -> 60), 0)))
    assertEquals(Allocation.split(100, Map("a" -> 40), rest = None), Right(Allocation.Portions(Map("a" -> 40), 60)))
    assertEquals(Allocation.split(100, Map("a" -> 0), rest = Some("b")), Right(Allocation.WholeTo("b")))
    assert(Allocation.split(100, Map("a" -> 101), rest = Some("b")).isLeft)

  test("a split that does not say where every minute goes is refused, not given to nobody"):
    assert(Allocation.validate(Allocation.Portions(Map("a" -> 240_000L), 0), block).isLeft)
    assert(Allocation.validate(Allocation.Portions(Map("a" -> 240_000L), 360_000L), block).isRight)
    assertEquals(Allocation.decode(Wire.obj("kind" -> Wire.Str("portions"), "ms" -> Wire.obj("a" -> Wire.Num(1)))), None)

  test("a split of back-to-back pieces fills them in order, and accounts for all of every piece"):
    assertEquals(
      Allocation.spread(Allocation.Portions(Map("a" -> 15L, "b" -> 20L), 5L), Seq("p1" -> 10L, "p2" -> 30L)),
      Vector("p1" -> Allocation.WholeTo("a"), "p2" -> Allocation.Portions(Map("a" -> 5L, "b" -> 20L), 5L))
    )
