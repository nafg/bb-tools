package billingcore

import activitycore.{Signal, SignalKind}

class StretchEvidenceTest extends munit.FunSuite:
  private def at(seconds: Int): Long                                                = 1_000_000_000L + seconds * 1000L
  private def sig(id: String, thread: String, kind: SignalKind, from: Int, to: Int) =
    Signal(id, thread, kind, at(from), at(to), "app")

  test("a bridged thread shows the signals on either side of the stretch, and what happened inside it"):
    // A was in view, then B; A's next signal comes back after the stretch, so A's gap was bridged across it.
    val signals = Seq(
      sig("a1", "a", SignalKind.View, 0, 10),
      sig("a0", "a", SignalKind.View, -100, -90),
      sig("b1", "b", SignalKind.View, 10, 60),
      sig("b2", "b", SignalKind.Message, 30, 30),
      sig("a2", "a", SignalKind.View, 200, 210),
      sig("a3", "a", SignalKind.View, 300, 310)
    )
    assertEquals(
      StretchEvidence.around(signals, Set("a", "b"), at(10), at(200)).map(_.id),
      Vector("a1", "b1", "b2", "a2")
    )

  test("the agent's turns and other threads are left out"):
    val signals = Seq(
      sig("t", "a", SignalKind.Turn, 0, 100),
      sig("c", "c", SignalKind.View, 0, 100),
      sig("b", "b", SignalKind.Playback, 20, 40)
    )
    assertEquals(StretchEvidence.around(signals, Set("a", "b"), at(10), at(50)).map(_.id), Vector("b"))

  test("a message at the stretch's start is inside it; one at its end is after it"):
    val signals = Seq(sig("s", "a", SignalKind.Message, 10, 10), sig("e", "a", SignalKind.Message, 50, 50))
    assertEquals(StretchEvidence.around(signals, Set("a"), at(10), at(50)).map(_.id), Vector("s", "e"))
