package billingcore

class DecisionsTest extends munit.FunSuite:
  private val Day                    = "2026-10-19"
  private def at(minutes: Int): Long = 1_000_000_000L + minutes * 60_000L
  private val ab                     = Set("a", "b")
  private def key(from: Int, to: Int) = BlockKey(Day, at(from), at(to), ab)
  private def block(from: Int, to: Int) = OverlapBlock(Day, at(from), at(to), ab)

  test("a block's own decision is its decision"):
    assertEquals(
      Decisions.resolve(Seq(block(0, 10)), Map(key(0, 10) -> Allocation.WholeTo("a"))),
      Map(key(0, 10) -> Allocation.WholeTo("a"))
    )

  test("pieces that cover a block exactly decide it, joined"):
    val whole = Map(key(0, 4) -> Allocation.WholeTo("b"), key(4, 10) -> Allocation.WholeTo("b"))
    assertEquals(Decisions.resolve(Seq(block(0, 10)), whole), Map(key(0, 10) -> Allocation.WholeTo("b")))
    val mixed = Map(key(0, 4) -> Allocation.WholeTo("a"), key(4, 10) -> Allocation.Nobody)
    assertEquals(
      Decisions.resolve(Seq(block(0, 10)), mixed),
      Map(key(0, 10) -> Allocation.Portions(Map("a" -> 4 * 60_000L)))
    )

  test("pieces that leave a gap, or are of other threads, decide nothing"):
    assertEquals(Decisions.resolve(Seq(block(0, 10)), Map(key(0, 4) -> Allocation.WholeTo("a"))), Map.empty)
    val other = Map(BlockKey(Day, at(0), at(10), Set("a", "c")) -> Allocation.WholeTo("a"))
    assertEquals(Decisions.resolve(Seq(block(0, 10)), other), Map.empty)

  test("a shared stretch whose time was sent keeps its decision"):
    val sent = Coverage.of(Seq(Span("a", at(8), at(20))))
    val toA  = Some(Allocation.WholeTo("a"))
    val toB  = Some(Allocation.WholeTo("b"))
    def refusing(k: BlockKey, now: Option[Allocation], next: Option[Allocation]) =
      Decisions.refusing(k, now, next, Decisions.sentFor(k, sent))
    assertEquals(refusing(key(0, 10), toA, toB), Set("a"))
    assertEquals(refusing(key(0, 10), toA, None), Set("a"))
    assertEquals(refusing(key(0, 10), toA, toA), Set.empty[String])
    assertEquals(refusing(key(20, 30), toA, toB), Set.empty[String])

  test("a shared stretch whose time was sent before anyone decided it goes to no other thread"):
    val sent = Coverage.of(Seq(Span("a", at(0), at(10))))
    def next(a: Allocation) = Decisions.refusing(key(0, 10), None, Some(a), Decisions.sentFor(key(0, 10), sent))
    assertEquals(next(Allocation.WholeTo("a")), Set.empty[String])
    assertEquals(next(Allocation.Nobody), Set.empty[String])
    assertEquals(next(Allocation.WholeTo("b")), Set("a"))
    assertEquals(next(Allocation.Portions(Map("a" -> 1L, "b" -> 1L))), Set("a"))

  test("the pieces of a key are the stored keys inside it with its threads"):
    val stored = Seq(key(0, 4), key(4, 10), key(10, 12), BlockKey(Day, at(0), at(4), Set("a")), key(0, 10))
    assertEquals(Decisions.piecesOf(key(0, 10), stored).toSet, Set(key(0, 4), key(4, 10)))

  test("a split of back-to-back pieces fills them in order, and never gives a piece more than it holds"):
    val pieces = Seq("p1" -> 10L, "p2" -> 30L)
    assertEquals(
      Allocation.spread(Map("a" -> 15L, "b" -> 20L), pieces),
      Vector("p1" -> Allocation.Portions(Map("a" -> 10L)), "p2" -> Allocation.Portions(Map("a" -> 5L, "b" -> 20L)))
    )
