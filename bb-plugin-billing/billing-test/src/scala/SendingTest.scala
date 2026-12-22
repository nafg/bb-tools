package billing

import bbplugin.Dyn.str
import billingcore.*
import munit.{FunSuite, Location}

import scala.concurrent.Future
import scala.scalajs.js

class SendingTest extends FunSuite:
  private val thread = "thr_a"
  private val other  = "thr_b"
  private val target = ZohoTarget("1", "Site", "2", "Coding", "3", "Client")

  private def at(iso: String): Long = js.Date.parse(iso).toLong

  // Two pieces of work on one day, whose time is rounded up once between them, and one on the next.
  private val entries  = Vector(
    EntryToSend(Vector(Span(thread, at("2026-11-02T14:00:00Z"), at("2026-11-02T14:05:20Z"))), "2026-11-02", 6, "First piece"),
    EntryToSend(Vector(Span(thread, at("2026-11-02T15:00:00Z"), at("2026-11-02T15:07:20Z"))), "2026-11-02", 7, "Second piece"),
    EntryToSend(Vector(Span(thread, at("2026-11-03T14:00:00Z"), at("2026-11-03T14:02:01Z"))), "2026-11-03", 3, "Third piece")
  )
  private val recorded = entries.flatMap(_.spans)
  private val everyone = Confirmed(target, seenInZoho = Set.empty, entries)

  private def send(confirmed: Confirmed)     = BillingRpc.SubmitEntries(thread, confirmed)
  private def inZoho(zoho: FakeZoho)         = zoho.entries.map(e => (e.day, e.logTime, e.notes))
  private def asConfirmed(e: EntryToSend)    = (e.day, f"00:${e.billedMinutes}%02d", e.notes)
  private def submissions(reply: js.Dynamic) =
    reply.submissions.asInstanceOf[js.Array[js.Dynamic]].map(s => str(s.id)).toVector

  private def inTurn[A](cases: Vector[A])(check: A => Future[Unit]): Future[Unit] =
    cases.foldLeft(Future.unit)((done, c) => done.flatMap(_ => check(c)))

  private def refused(request: Future[js.Dynamic], because: String)(using Location): Future[Unit] =
    request.transform(result => scala.util.Success(result.failed.toOption)).map { why =>
      assert(why.exists(_.getMessage.contains(because)), s"not refused because \"$because\": $why")
    }

  test("time can be billed again only when Zoho certainly does not have its entry, however Zoho answered") {
    import ZohoAnswer.*
    val uncertain = Vector(BreaksOff(true), BreaksOff(false), Fails(500, true), Fails(500, false), Fails(408, true))
    val answers   = Vector.fill(entries.size)(Accepts) +:
      (for before <- entries.indices.toVector; bad <- Refuses +: uncertain yield Vector.fill(before)(Accepts) :+ bad)
    inTurn(answers) { answers =>
      val zoho          = FakeZoho()
      val server        = TestServer(recorded, target)
      zoho.answers = answers
      val asked         = entries.take(answers.size)
      val (gone, there) = asked.zip(answers).partition(_._2 == Refuses)
      for
        reply <- server(send(everyone))
        left  <- server.unbilled(thread)
      yield
        assertEquals(left, (gone.map(_._1) ++ entries.drop(asked.size)).flatMap(_.spans).toSet, answers)
        assertEquals(zoho.creates, asked.size, answers)
        assertEquals(submissions(reply).size, answers.count(_ == Accepts), answers)
        assertEquals(str(reply.failure).isEmpty, answers.forall(_ == Accepts), answers)
        assertEquals(
          inZoho(zoho),
          there.collect { case (e, Accepts | BreaksOff(true) | Fails(_, true)) => asConfirmed(e) },
          answers
        )
    }
  }

  test("time being sent when the plugin restarts counts as sent, as Zoho may have its entry") {
    val zoho = FakeZoho()
    val db   = SqliteDatabase(":memory:")
    zoho.answers = Vector(ZohoAnswer.Accepts, ZohoAnswer.Hangs)
    val before = TestServer(recorded, target, db)
    val _      = before(send(everyone))
    def asked: Future[Unit] =
      if zoho.creates == 2 then Future.unit
      else js.Promise[Unit]((done, _) => { val _ = js.timers.setTimeout(1) { val _ = done(()) } }).toFuture.flatMap(_ => asked)
    for
      _    <- asked
      left <- TestServer(recorded, target, db).unbilled(thread)
    yield assertEquals(left, entries.last.spans.toSet)
  }

  test("a send confirmed twice, even at the same moment, reaches Zoho once") {
    val zoho   = FakeZoho()
    val server = TestServer(recorded, target)
    val first  = server(send(everyone))
    val second = server(send(everyone))
    for
      _ <- first
      _ <- refused(second, "changed after it was confirmed")
      _ <- refused(server(send(everyone)), "changed after it was confirmed")
    yield assertEquals(inZoho(zoho), entries.map(asConfirmed))
  }

  test("nothing of a send goes to Zoho when some of its time stopped being billable after it was confirmed") {
    val last   = entries.last.spans.head
    val shared = BlockKey.parse(s"2026-11-03|${last.start}|${last.end}|$thread,$other").get
    inTurn(Vector[BillingRpc[?]](
      BillingRpc.SetExcluded(Vector(last), excluded = true),
      BillingRpc.Settle(thread, Vector(last)),
      BillingRpc.Decide(Vector(Decision(shared, Some(Allocation.WholeTo(other))))),
      BillingRpc.Decide(Vector(Decision(shared, None))),
      BillingRpc.MarkUnbillable(thread)
    )) { change =>
      val zoho   = FakeZoho()
      val server = TestServer(recorded :+ last.copy(threadId = other), target)
      for
        _ <- server(BillingRpc.Decide(Vector(Decision(shared, Some(Allocation.WholeTo(thread))))))
        _ <- server(change)
        _ <- refused(server(send(everyone)), "changed after it was confirmed")
      yield assertEquals(zoho.creates, 0, change)
    }
  }

  test("an entry is not sent for more minutes than its day still comes to after what was sent since it was confirmed") {
    val zoho                = FakeZoho()
    val server              = TestServer(recorded, target)
    val Vector(first, next) = entries.take(2): @unchecked
    // On its own 7m 20s is 8 minutes; after the 5m 20s sent as 6, the day's 12m 40s leaves it 7.
    val alone               = next.copy(billedMinutes = 8)
    for
      _ <- server(send(everyone.copy(entries = Vector(first))))
      _ <- server(send(everyone.copy(entries = Vector(alone)))).map(reply => assert(str(reply.failure).contains("changed after it was confirmed")))
    yield assertEquals(inZoho(zoho), Vector(asConfirmed(first)))
  }

  test("an entry made in Zoho by hand on a day of the send stops it, unless the user was shown that entry") {
    val zoho   = FakeZoho()
    val server = TestServer(recorded, target)
    val byHand = EntryInZoho("by-hand", entries.head.day, "00:05", "First piece")
    for
      // Zoho was read before the entry was made.
      _ <- server.unbilled(thread)
      _  = zoho.entries = Vector(byHand)
      _ <- refused(server(send(everyone)), "made outside bb")
      _  = assertEquals(zoho.creates, 0)
      _ <- server(send(everyone.copy(seenInZoho = Set(byHand.id))))
    yield assertEquals(zoho.creates, entries.size)
  }

  test("an undone send leaves nothing in Zoho and its time to bill; until Zoho has deleted its entry, it stands") {
    import ZohoAnswer.*
    inTurn(Vector(Refuses, BreaksOff(true), BreaksOff(false), Fails(500, true))) { answer =>
      val zoho   = FakeZoho()
      val server = TestServer(recorded, target)
      for
        reply <- server(send(everyone))
        last   = submissions(reply).last
        _      = zoho.answers = Vector(answer)
        _     <- refused(server(BillingRpc.Undo(last)), "still stands")
        left  <- server.unbilled(thread)
        _      = assertEquals(left, Set.empty, answer)
        _     <- inTurn(submissions(reply))(id => server(BillingRpc.Undo(id)).map(_ => ()))
        left  <- server.unbilled(thread)
      yield
        assertEquals(left, recorded.toSet, answer)
        assertEquals(zoho.entries, Vector.empty, answer)
    }
  }
