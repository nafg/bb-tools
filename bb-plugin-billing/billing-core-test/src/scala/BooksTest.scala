package billingcore

import org.scalacheck.{Gen, Prop}

/** What one user does over time, applied to books the way the plugin applies it. */
private final case class Ledgers(
  recording: Vector[DayInterval],
  covering: Vector[CoveredBy] = Vector.empty,
  struck: Vector[Span] = Vector.empty,
  divisions: Vector[Division] = Vector.empty):

  val books: Books = Books.of(Books.Sources(
    recording,
    deleted = Set.empty,
    messageTimes = Map.empty,
    covering,
    Coverage.of(struck),
    divisions,
    traces = Map.empty,
    bills = Ledgers.Threads.toSet
  ))

  def unbilled(thread: String): Vector[LedgerStretch] = books.stretchesOf(thread).filter(_.state == StretchState.Unbilled)

  /** The books with it decided, or as they are when it may not be. */
  def decide(key: BlockKey, allocation: Option[Allocation]): Ledgers =
    books.divide(Decision(key, allocation)).fold(_ => this, d => copy(divisions = d +: divisions.filterNot(_.key == key)))

  def decide(key: BlockKey, allocation: Allocation): Ledgers = decide(key, Some(allocation))

  /** The thread's unbilled time, sent when nothing in it waits for a decision. */
  def send(thread: String): Ledgers =
    val plan = books.plan(unbilled(thread))
    if plan.undecided.nonEmpty then this
    else copy(covering = covering ++ plan.spans.map(CoveredBy(s"s${covering.size}", billed = true, _)))

private object Ledgers:
  val Threads = Vector("a", "b", "c")

class BooksTest extends munit.ScalaCheckSuite:
  import Ledgers.Threads
  private val Day                                      = "2026-10-19"
  private def at(minutes: Int): Long                   = 1_000_000_000L + minutes * 60_000L
  private def span(thread: String, from: Int, to: Int) = DayInterval(Day, thread, at(from), at(to))
  private def minutes(ms: Long): Long                  = ms / 60_000

  private enum Act:
    case Decide(which: Int, how: Int)
    case Undecide(which: Int)
    case Send(thread: String)
    case Settle(thread: String)
    case Undo(which: Int)
    case LeaveOut(thread: String, from: Int, to: Int)
    /** The recorder adds time, also to the past. */
    case Record(interval: DayInterval)

  private val thread   = Gen.oneOf(Threads)
  private val interval =
    for t <- thread; from <- Gen.choose(0, 60); length <- Gen.choose(1, 25) yield DayInterval(Day, t, from.toLong, (from + length).toLong)
  private val act: Gen[Act] = Gen.frequency(
    5 -> Gen.zip(Gen.choose(0, 99), Gen.choose(0, 99)).map(Act.Decide(_, _)),
    1 -> Gen.choose(0, 99).map(Act.Undecide(_)),
    4 -> thread.map(Act.Send(_)),
    1 -> thread.map(Act.Settle(_)),
    1 -> Gen.choose(0, 99).map(Act.Undo(_)),
    1 -> Gen.zip(thread, Gen.choose(0, 60), Gen.choose(1, 20)).map((t, from, length) => Act.LeaveOut(t, from, from + length)),
    2 -> interval.map(Act.Record(_))
  )

  private def allocation(block: SharedBlock, how: Int): Allocation =
    val threads = block.threadIds.toVector.sorted
    how % 4 match
      case 0 => Allocation.Nobody
      case 1 => Allocation.split(block.durationMs, Map(threads.head -> (how % block.durationMs)), Some(threads.last)).toOption.get
      case _ => Allocation.WholeTo(threads(how % threads.size))

  private def next(l: Ledgers, a: Act): Ledgers =
    a match
      case Act.Decide(which, how)      =>
        if l.books.shared.isEmpty then l
        else
          val b = l.books.shared(which % l.books.shared.size)
          l.decide(b.key, allocation(b, how))
      case Act.Undecide(which)         => 
        if l.books.shared.isEmpty then l
        else l.decide(l.books.shared(which % l.books.shared.size).key, None)
      case Act.Send(t)                 => l.send(t)
      case Act.Settle(t)               =>
        l.copy(covering = l.covering ++ l.unbilled(t).map(s => CoveredBy(s"s${l.covering.size}", billed = false, Span(t, s.window.start, s.window.end))))
      case Act.Undo(which)             =>
        val ids = l.covering.map(_.submissionId).distinct
        if ids.isEmpty then l else l.copy(covering = l.covering.filterNot(_.submissionId == ids(which % ids.size)))
      case Act.LeaveOut(t, from, to)   => l.copy(struck = l.struck :+ Span(t, from, to))
      case Act.Record(i)               =>
        // One thread's recorded intervals never overlap.
        val own = Ranges.union((l.recording :+ i).filter(_.threadId == i.threadId).map(r => (r.start, r.end)))
        l.copy(recording = l.recording.filterNot(_.threadId == i.threadId) ++ own.map((s, e) => DayInterval(Day, i.threadId, s, e)))

  /** Every state reached by some random days of work, deciding, sending and undoing. */
  private val histories: Gen[Vector[Ledgers]] =
    for
      recorded <- Gen.listOfN(5, interval)
      acts     <- Gen.listOf(act)
    yield (recorded.map(Act.Record(_)) ++ acts).scanLeft(Ledgers(Vector.empty))(next).toVector

  private def everywhere(holds: Ledgers => Boolean): Prop = Prop.forAll(histories)(_.forall(holds))

  /** Each instant of recorded time, with the threads recorded in it. */
  private def instants(l: Ledgers): Vector[(Long, Set[String])] =
    (0L until 90L).toVector.map(i => i -> l.recording.filter(r => r.start <= i && i < r.end).map(_.threadId).toSet).filter(_._2.nonEmpty)

  property("every recorded instant has exactly one holder, whatever was decided, sent, undone or recorded since"):
    everywhere { l =>
      val held = l.books.ownership.stretches.flatMap(_.parts)
      instants(l).forall((i, _) => held.count(p => p.start <= i && i < p.end) == 1) &&
      held.map(_.durationMs).sum == instants(l).size
    }

  property("no instant is ever sent to Zoho twice"):
    everywhere { l =>
      val sent = l.covering.filter(_.billed).map(_.span).sortBy(_.start)
      sent.zip(sent.drop(1)).forall((x, y) => x.end <= y.start)
    }

  property("time that is a thread's and was not sent is in one of its stretches that is unbilled, left out or settled"):
    everywhere { l =>
      l.books.ownership.stretches.flatMap(_.parts).forall {
        case p @ Held(_, _, Holder.Unsent(t)) =>
          val open = l.books.stretchesOf(t).filter(s =>
            s.state match
              case StretchState.Unbilled | StretchState.LeftOut | StretchState.Settled(_) => true
              case _                                                                      => false
          ).flatMap(_.own)
          Ranges.minus((p.start, p.end), open.map(o => (o.start, o.end))).isEmpty
        case _                                => true
      }
    }

  property("a thread's stretches are its recording, each with all of its time accounted for"):
    everywhere { l =>
      Threads.forall { t =>
        val stretches = l.books.stretchesOf(t)
        Ranges.union(stretches.map(s => (s.window.start, s.window.end))) ==
          Ranges.union(l.recording.filter(_.threadId == t).map(r => (r.start, r.end))) &&
        stretches.forall(s => s.ownMs + s.undecidedMs + s.nobodyMs + s.others.values.sum == s.window.durationMs) &&
        Ledger.totals(stretches).recordedMs == stretches.map(_.window.durationMs).sum
      }
    }

  property("what a plan bills may be billed until it is sent, settled or left out, and never after"):
    everywhere { l =>
      Threads.forall { t =>
        val stretches = l.unbilled(t)
        val spans     = l.books.plan(stretches).spans
        def after(change: Ledgers) = spans.isEmpty || !change.books.mayBill(spans)
        l.books.mayBill(spans) && (spans.isEmpty || !l.books.mayBill(spans ++ spans.take(1))) &&
        after(l.copy(covering = l.covering ++ spans.map(CoveredBy("next", billed = true, _)))) &&
        after(l.copy(covering = l.covering ++ stretches.map(s => CoveredBy("next", billed = false, Span(t, s.window.start, s.window.end))))) &&
        after(l.copy(struck = l.struck ++ spans.take(1)))
      }
    }

  property("what a plan is priced at is exactly the time its submission records, and sending it leaves none of that to bill"):
    everywhere { l =>
      Threads.forall { t =>
        val plan  = l.books.plan(l.unbilled(t))
        val after = l.send(t)
        plan.totalMs == plan.spans.map(_.durationMs).sum && plan.byDay.map(_._2.totalMs).sum == plan.totalMs &&
        (plan.undecided.nonEmpty || after.unbilled(t).map(_.ownMs).sum == 0)
      }
    }

  /** Who has each instant. */
  private def holders(l: Ledgers): Map[Long, Holder] =
    l.books.ownership.stretches.flatMap(_.parts).flatMap(p => (p.start until p.end).map(_ -> p.holder)).toMap

  property("a send, and the undoing of any send, changes who has no time but the time that was sent"):
    everywhere { l =>
      l.covering.filter(_.billed).map(_.submissionId).distinct.forall { id =>
        val (undone, rest) = l.covering.partition(_.submissionId == id)
        val without        = holders(l.copy(covering = rest))
        holders(l).forall((i, holder) => undone.exists(c => c.span.start <= i && i < c.span.end) || without(i) == holder)
      }
    }

  property("undoing a send brings back exactly what was there before it"):
    everywhere(l => Threads.forall { t =>
      val sent = l.send(t)
      sent.copy(covering = sent.covering.take(l.covering.size)).books.stretches == l.books.stretches
    })

  property("a decision shown before it is saved is what the books say once it is"):
    Prop.forAll(histories, Gen.choose(0, 99)) { (ls, how) =>
      ls.forall(l =>
        l.books.shared.forall { b =>
          val a     = allocation(b, how)
          def saved = l.decide(b.key, a).books.shared.find(_.key == b.key)
          l.books.divide(Decision(b.key, Some(a))).isLeft || saved.contains(b.decided(Some(a)))
        }
      )
    }

  test("time decided for one thread is still its to bill after the other thread in it was sent first"):
    val shared = BlockKey(Day, at(10), at(20), Set("a", "b"))
    val l      = Ledgers(Vector(span("a", 0, 30), span("b", 10, 20))).decide(shared, Allocation.WholeTo("b")).send("a")
    assertEquals(l.covering.map(_.span), Vector(Span("a", at(0), at(10)), Span("a", at(20), at(30))))
    assertEquals(l.unbilled("b").map(s => (s.key, minutes(s.ownMs))), Vector(s"b|${at(10)}|${at(20)}" -> 10L))
    assertEquals(l.books.plan(l.unbilled("b")).totalsByDay, Map(Day -> 600_000L))

  test("sending one side of a split leaves the other its side, also where only the one was there for some of it"):
    val shared = BlockKey(Day, at(0), at(20), Set("a", "b"))
    val split  = Allocation.Portions(Map("a" -> 6 * 60_000L, "b" -> 14 * 60_000L), nobodyMs = 0)
    val l      = Ledgers(Vector(span("a", 0, 20), span("b", 0, 20))).decide(shared, split).copy(recording = Vector(span("a", 0, 5), span("a", 10, 20), span("b", 0, 20)))
    val before = l.unbilled("a").map(_.own)
    assertEquals(l.send("b").unbilled("a").map(_.own), before)
    assertEquals(l.send("b").books.shared.map(_.undecidedMs).sum, 0L)

  test("time recorded for a thread after another was sent for it is not asked about, and not billed again"):
    val sent = Ledgers(Vector(span("a", 0, 30))).send("a")
    val l    = sent.copy(recording = sent.recording :+ span("b", 10, 40))
    assertEquals(l.books.shared, Vector.empty)
    assertEquals(l.unbilled("b").map(s => (minutes(s.window.durationMs), minutes(s.ownMs), s.others.view.mapValues(minutes).toMap)), Vector((30L, 10L, Map("a" -> 20L))))

  test("a decision holds for the time it was made on when more of the same is recorded, and only the new time is asked about"):
    val before = Ledgers(Vector(span("a", 0, 10), span("b", 0, 10))).decide(BlockKey(Day, at(0), at(10), Set("a", "b")), Allocation.WholeTo("a"))
    val after  = before.copy(recording = Vector(span("a", 0, 15), span("b", 0, 15)))
    assertEquals(after.books.shared.map(b => (minutes(b.shares("a")), minutes(b.undecidedMs))), Vector((10L, 5L)))

  test("a decision holds however its stretch is cut later, except where a thread it did not know of was there too"):
    val before = Ledgers(Vector(span("a", 0, 20), span("b", 0, 20))).decide(BlockKey(Day, at(0), at(20), Set("a", "b")), Allocation.WholeTo("b"))
    val after  = before.copy(recording = Vector(span("a", 5, 25), span("b", 0, 30), span("c", 10, 12)))
    assertEquals(
      after.books.shared.map(b => (minutes(b.start - at(0)), minutes(b.durationMs), b.shares.view.mapValues(minutes).toMap, minutes(b.undecidedMs))),
      Vector((5L, 5L, Map("b" -> 5L), 0L), (10L, 2L, Map.empty, 2L), (12L, 13L, Map("b" -> 8L), 5L))
    )

  test("taking a decision back opens all of its stretch again, whatever was decided on parts of it before"):
    val pieces = Ledgers(Vector(span("a", 0, 20), span("b", 0, 20)))
      .decide(BlockKey(Day, at(0), at(8), Set("a", "b")), Allocation.WholeTo("a"))
      .decide(BlockKey(Day, at(8), at(20), Set("a", "b")), Allocation.WholeTo("b"))
    val whole  = pieces.books.shared.head
    assertEquals(whole.undecidedMs, 0L)
    assertEquals(pieces.decide(whole.key, None).books.shared.map(b => minutes(b.undecidedMs)), Vector(20L))

  test("one thread's window with time given away in it is one stretch, before and after it is sent"):
    val l = Ledgers(Vector(span("a", 0, 30), span("b", 10, 20))).decide(BlockKey(Day, at(10), at(20), Set("a", "b")), Allocation.WholeTo("b"))
    assertEquals(l.books.stretchesOf("a").map(s => (s.state, minutes(s.keptMs), minutes(s.givenMs))), Vector((StretchState.Unbilled, 20L, 10L)))
    assertEquals(l.send("a").books.stretchesOf("a").map(s => (s.state, minutes(s.keptMs))), Vector((StretchState.Sent("s0"), 20L)))
    assertEquals(l.books.stretchesOf("b").map(_.state), Vector(StretchState.Unbilled))

  test("a stretch all of whose time went to others is given away"):
    val l = Ledgers(Vector(span("a", 0, 10), span("b", 0, 10))).decide(BlockKey(Day, at(0), at(10), Set("a", "b")), Allocation.WholeTo("b"))
    assertEquals(l.books.stretchesOf("a").map(_.state), Vector(StretchState.GivenAway(Set("b"))))

  test("a settled stretch, a strike-out and timer evidence each give their state, and only what is unbilled is taken without asking"):
    val trace = ZohoTrace.TimerRan(at(30), at(40), "x")
    val l     = Ledgers(
      Vector(span("a", 0, 20), span("a", 22, 28), span("a", 30, 40)),
      covering = Vector(CoveredBy("s1", billed = false, Span("a", at(0), at(10)))),
      struck = Vector(Span("a", at(10), at(20)))
    )
    val books = Books.of(l.books.sources.copy(traces = Map("a" -> Vector(trace))))
    assertEquals(
      books.stretches.map(_.state),
      Vector(StretchState.Settled("s1"), StretchState.LeftOut, StretchState.Unbilled, StretchState.InZohoByHand(trace))
    )
    assertEquals(DraftPick.AllUnbilled.of(books.stretches).map(_.id), Vector(StretchId("a", at(22))))
    // Named, the one in Zoho by hand can go too; what is settled or struck out cannot.
    assertEquals(DraftPick.These(books.stretches.map(_.id).toSet).of(books.stretches).map(_.id), Vector(StretchId("a", at(22)), StretchId("a", at(30))))

  test("a long window is cut the same everywhere, and its messages not having been read is an error, not another cut"):
    val sources = Ledgers(Vector(span("a", 0, 10))).books.sources.copy(recording = Vector(span("a", 0, 200)))
    val books   = Books.of(sources.copy(messageTimes = Map("a" -> Vector(at(30), at(65), at(100)))))
    assertEquals(books.stretches.map(s => minutes(s.window.durationMs)), Vector(65L, 135L))
    intercept[IllegalStateException](Books.of(sources))

  test("one click gives a shared stretch to its only client thread, and leaves one with two clients to be decided"):
    val sources = Ledgers(Vector(span("a", 0, 30), span("b", 10, 20))).books.sources
    def sole(bills: String*) =
      val books = Books.of(sources.copy(bills = bills.toSet))
      Submissions.soleBillableDecisions(books.plan(books.stretchesOf("a")).undecided).flatMap(_.allocation)
    assertEquals(sole("a"), Vector(Allocation.WholeTo("a")))
    assertEquals(sole("a", "b"), Vector.empty)

  test("a decision made on a shared stretch that has grown since is about what it was made on, and leaves the rest open"):
    val before = Ledgers(Vector(span("a", 0, 10), span("b", 0, 10)))
    val after  = before.copy(recording = Vector(span("a", 0, 15), span("b", 0, 15)))
    val asked  = Decision(before.books.shared.head.key, Some(Allocation.WholeTo("a")))
    val books  = after.decide(asked.key, asked.allocation).books
    assertEquals(books.shared.map(b => (b.shares, minutes(b.undecidedMs))), Vector((Map("a" -> 10 * 60_000L), 5L)))

  test("a decision made on a stretch as it was before it was decided otherwise is refused, and one made on it as it is now is not"):
    val ledgers = Ledgers(Vector(span("a", 0, 10), span("b", 0, 10)))
    val looked  = ledgers.books.shared.head
    val decided = ledgers.decide(looked.key, Allocation.WholeTo("a"))
    def asked(on: SharedBlock) = decided.books.divide(Decision(on.key, Some(Allocation.WholeTo("b")), Some(on.seen)))
    assert(asked(looked).isLeft)
    assert(asked(decided.books.shared.head).isRight)

  test("a split that does not account for all of a stretch, or gives away what was sent of it, is refused"):
    val sent = Ledgers(Vector(span("a", 0, 10), span("b", 0, 10)), covering = Vector(CoveredBy("s1", billed = true, Span("a", at(0), at(6)))))
    val key  = BlockKey(Day, at(0), at(10), Set("a", "b"))
    def asked(a: Allocation) = sent.books.divide(Decision(key, Some(a)))
    assert(asked(Allocation.Portions(Map("b" -> 60_000L), nobodyMs = 0)).isLeft)
    assert(asked(Allocation.Portions(Map("b" -> 8 * 60_000L), nobodyMs = 2 * 60_000L)).isLeft)
    assert(asked(Allocation.WholeTo("b")).isRight)
