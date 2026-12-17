package activitycore

import SignalKind.*

class IntervalsTest extends munit.FunSuite:
  private val Gap = 5 * 60 * 1000L
  private val T0  = 1_000_000_000_000L

  private def signal(thread: String, kind: SignalKind, start: Long, end: Long, id: String = "") =
    Signal(if id.isEmpty then s"$thread-$kind-$start" else id, thread, kind, T0 + start, T0 + end, "test")

  private def derive(signals: Signal*): Vector[Interval] =
    Intervals.derive(signals, Gap, T0, T0 + 24 * 3600 * 1000L).map(i => i.copy(start = i.start - T0, end = i.end - T0))

  test("signals within the gap on one thread join into one interval"):
    assertEquals(
      derive(signal("a", Speech, 0, 10_000), signal("a", Message, 60_000, 60_000), signal("a", View, 70_000, 300_000)),
      Vector(Interval("a", 0, 300_000, Set(Speech, Message, View)))
    )

  test("a gap of exactly the threshold still joins; one longer splits and counts nothing"):
    assertEquals(
      derive(signal("a", Speech, 0, 1000), signal("a", Speech, 1000 + Gap, 2000 + Gap)),
      Vector(Interval("a", 0, 2000 + Gap, Set(Speech)))
    )
    assertEquals(
      derive(signal("a", Speech, 0, 1000), signal("a", Speech, 1001 + Gap, 2000 + Gap)),
      Vector(Interval("a", 0, 1000, Set(Speech)), Interval("a", 1001 + Gap, 2000 + Gap, Set(Speech)))
    )

  test("threads are independent and their intervals overlap freely"):
    assertEquals(
      derive(signal("b", View, 0, 30_000), signal("a", View, 0, 30_000)),
      Vector(Interval("a", 0, 30_000, Set(View)), Interval("b", 0, 30_000, Set(View)))
    )

  test("a span contained in an earlier one does not shorten the interval"):
    assertEquals(
      derive(signal("a", View, 0, 100_000), signal("a", Speech, 10_000, 20_000)),
      Vector(Interval("a", 0, 100_000, Set(View, Speech)))
    )

  test("a lone typed message is a zero-length interval"):
    assertEquals(derive(signal("a", Message, 5000, 5000)), Vector(Interval("a", 5000, 5000, Set(Message))))

  test("intervals are clipped to the window, and signals outside it still join those inside"):
    val from = T0 + 100_000
    val to   = T0 + 200_000
    val clipped = Intervals.derive(
      Seq(signal("a", View, 50_000, 150_000), signal("a", View, 150_000 + Gap, 400_000)),
      Gap,
      from,
      to
    )
    assertEquals(clipped, Vector(Interval("a", from, to, Set(View))))

  test("a point signal on the window's end edge or beyond is dropped"):
    val from = T0 + 100_000
    val to   = T0 + 200_000
    assertEquals(Intervals.derive(Seq(signal("a", Message, 200_000, 200_000)), 0, from, to), Vector.empty)
    assertEquals(Intervals.derive(Seq(signal("a", Message, 99_999, 99_999)), 0, from, to), Vector.empty)
    assertEquals(
      Intervals.derive(Seq(signal("a", Message, 100_000, 100_000)), 0, from, to),
      Vector(Interval("a", from, from, Set(Message)))
    )

  test("a span ending exactly at the window start contributes nothing"):
    assertEquals(Intervals.derive(Seq(signal("a", View, 0, 100_000)), 0, T0 + 100_000, T0 + 200_000), Vector.empty)

  test("no signals, no intervals"):
    assertEquals(derive(), Vector.empty)

  private val Cap  = 10 * 60 * 1000L
  private val Rules = AttentionRules(Cap, T0)

  private def turn(thread: String, start: Long, end: Long) = AgentSpan(thread, T0 + start, T0 + end, Starter.User)

  private def waited(turns: Seq[AgentSpan], attention: Signal*): Vector[(Long, Long)] =
    Intervals.waited(turns, attention, Gap, Rules).map(s => (s.start - T0, s.end - T0))

  test("a turn the user came back to within the gap counts; a turn they did not come back to does not"):
    val t = turn("a", 0, 8 * 60_000)
    assertEquals(waited(Seq(t), signal("a", Message, 8 * 60_000 + Gap, 8 * 60_000 + Gap)), Vector((0L, 8 * 60_000L)))
    assertEquals(waited(Seq(t), signal("a", Message, 8 * 60_000 + Gap + 1, 8 * 60_000 + Gap + 1)), Vector.empty)

  test("coming back to another thread does not count a turn"):
    assertEquals(waited(Seq(turn("a", 0, 60_000)), signal("b", Speech, 90_000, 95_000)), Vector.empty)

  test("watching the turn finish counts as coming back"):
    assertEquals(waited(Seq(turn("a", 0, 60_000)), signal("a", View, 30_000, 120_000)), Vector((0L, 60_000L)))

  test("a turn longer than the cap counts none of it; one of exactly the cap counts whole"):
    val back = signal("a", Message, Cap + 1000, Cap + 1000)
    assertEquals(waited(Seq(turn("a", 0, Cap)), back), Vector((0L, Cap)))
    assertEquals(waited(Seq(turn("a", -1, Cap)), back), Vector.empty)

  test("a turn that starts before the rule took effect does not count"):
    assertEquals(waited(Seq(turn("a", -60_000, 0)), signal("a", Message, 1000, 1000)), Vector.empty)

  test("a waited turn joins the user's own signals by the gap rule"):
    val message = signal("a", Message, 0, 0)
    val reply   = signal("a", Message, 9 * 60_000, 9 * 60_000)
    val turns   = Intervals.waited(Seq(turn("a", 0, 6 * 60_000)), Seq(message, reply), Gap, Rules)
    assertEquals(derive(message +: reply +: turns*), Vector(Interval("a", 0, 9 * 60_000, Set(Message, Turn))))

  private def claimed(intervals: Seq[Interval], speech: Signal*): Vector[(String, Long, Long)] =
    Intervals.claimed(intervals.map(i => i.copy(start = i.start + T0, end = i.end + T0)), speech, T0)
      .map(i => (i.threadId, i.start - T0, i.end - T0))

  test("while the user speaks to one thread, another thread's interval loses that time"):
    // Typing to a at 10:00 and reading its reply; speaking to b from 10:06 to 10:09, scrolling a meanwhile.
    val a = Interval("a", 0, 10 * 60_000, Set(Message, View))
    val b = Interval("b", 6 * 60_000, 11 * 60_000, Set(Speech, Playback))
    assertEquals(
      claimed(Seq(a, b), signal("b", Speech, 6 * 60_000, 9 * 60_000)),
      Vector(("a", 0L, 6 * 60_000L), ("a", 9 * 60_000L, 10 * 60_000L), ("b", 6 * 60_000L, 11 * 60_000L))
    )

  test("a reply read aloud claims nothing: listening while reading another thread stays shared"):
    val a = Interval("a", 0, 60_000, Set(View))
    assertEquals(claimed(Seq(a), signal("b", Playback, 0, 60_000)), Vector(("a", 0L, 60_000L)))

  test("where the user spoke to both threads, each keeps the time"):
    val a = Interval("a", 0, 60_000, Set(Speech))
    assertEquals(
      claimed(Seq(a), signal("a", Speech, 0, 30_000), signal("b", Speech, 10_000, 40_000)),
      Vector(("a", 0L, 30_000L), ("a", 40_000L, 60_000L))
    )

  test("speech before the rules took effect claims nothing"):
    val a = Interval("a", -120_000, 60_000, Set(View))
    assertEquals(
      claimed(Seq(a), signal("b", Speech, -60_000, 30_000)),
      Vector(("a", -120_000L, 0L), ("a", 30_000L, 60_000L))
    )

  test("a typed message keeps its moment"):
    val a = Interval("a", 5000, 5000, Set(Message))
    assertEquals(claimed(Seq(a), signal("b", Speech, 0, 60_000)), Vector(("a", 5000L, 5000L)))

class SignalKindTest extends munit.FunSuite:
  test("names round-trip and unknown names are rejected"):
    SignalKind.values.foreach(kind => assertEquals(SignalKind.parse(kind.name), Some(kind)))
    assertEquals(SignalKind.parse("typing"), None)

  test("attention excludes the agent's turns"):
    assertEquals(SignalKind.Attention, SignalKind.values.toSet - SignalKind.Turn)
