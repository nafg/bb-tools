package billingcore

class PastDecisionsTest extends munit.FunSuite:
  private val key                                      = BlockKey("2026-10-19", 0L, 100L, Set("a", "b"))
  private def rec(thread: String, from: Int, to: Int)  = Interval(thread, from.toLong, to.toLong)
  private def part(from: Int, to: Int, thread: String) = Division.Part(from.toLong, to.toLong, Some(thread))
  private val split                                    = Decision(key, Some(Allocation.Portions(Map("a" -> 35L, "b" -> 65L), nobodyMs = 0)))
  // For some of the stretch only b was there.
  private val recorded                                 = Seq(rec("a", 0, 5), rec("a", 35, 100), rec("b", 0, 100))

  test("a split that fits what was sent stays as it was: each thread in turn gets the rest of its amount"):
    assertEquals(
      PastDecisions.divided(split, recorded, Seq(Span("b", 10, 30))).parts,
      Vector(part(0, 10, "a"), part(10, 30, "b"), part(30, 55, "a"), part(55, 100, "b"))
    )

  test("when one thread was sent for more than its amount, the other gets all that is left, and nothing is open again"):
    val sent = Seq(Span("b", 5, 35), Span("b", 40, 100))
    assertEquals(PastDecisions.divided(split, recorded, sent).parts, Vector(part(0, 5, "a"), part(5, 35, "b"), part(35, 40, "a"), part(40, 100, "b")))

  test("a split kept before it had to say what nobody gets, and one opened again, are still read"):
    val old = Wire.obj("kind" -> Wire.Str("portions"), "ms" -> Wire.obj("a" -> Wire.Num(35), "b" -> Wire.Num(64)))
    assertEquals(PastDecisions.decode(key, old), Some(Decision(key, Some(Allocation.Portions(Map("a" -> 35L, "b" -> 64L), 0)))))
    assertEquals(PastDecisions.decode(key, Wire.obj("kind" -> Wire.Str("undecided"))), Some(Decision(key, None)))
    assertEquals(PastDecisions.decode(key, Wire.obj("kind" -> Wire.Str("new"))), None)
