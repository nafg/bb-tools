package billingcore

class WireFormsTest extends munit.FunSuite:
  test("every stretch state survives the wire, and an unknown one is not taken for another"):
    val trace  = ZohoTrace.TimerRan(1000L, 2000L, "x")
    val states = Vector(
      StretchState.Unbilled,
      StretchState.LeftOut,
      StretchState.InZohoByHand(trace),
      StretchState.InZohoByHand(ZohoTrace.TimerLeftRunning(1000L, "x")),
      StretchState.Sent("s1"),
      StretchState.Settled("s1"),
      StretchState.GivenAway(Set("a", "b")),
      StretchState.GivenAway(Set.empty)
    )
    assertEquals(states.map(s => StretchState.decode(s.encode)), states.map(Some(_)))
    assertEquals(StretchState.decode(Wire.obj("kind" -> Wire.Str("new"))), None)
    assertEquals(StretchState.decode(Wire.obj("kind" -> Wire.Str("sent"))), None)

  test("a shared stretch survives the wire, and one whose shares cannot be read, or hold more than it, is not taken for undecided"):
    val block   = OverlapBlock("2026-10-19", 1000L, 2000L, Set("a", "b"))
    val decided = SharedBlock(block, Set("a"), Map("a" -> 400L), nobodyMs = 600L, sentFor = Map("a" -> 100L))
    val open    = SharedBlock(block, Set.empty, Map.empty, nobodyMs = 0, sentFor = Map.empty)
    assertEquals(SharedBlock.decode(decided.encode), Some(decided))
    assertEquals(SharedBlock.decode(open.encode), Some(open))
    assertEquals(SharedBlock.decode(Wire.Obj(open.encode.fields.filterNot(_._1 == "shares"))), None)
    assertEquals(SharedBlock.decode(decided.copy(nobodyMs = 601L).encode), None)
