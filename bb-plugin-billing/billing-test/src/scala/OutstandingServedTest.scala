package billing

import billingcore.*
import munit.FunSuite

import scala.concurrent.Future
import scala.scalajs.js

class OutstandingServedTest extends FunSuite:
  private val target           = ZohoTarget("1", "Site", "2", "Coding", "3", "Client")
  private val client           = Client("3", "Client")
  private val work             = js.Date.parse("2026-11-02T14:00:00Z").toLong
  private def worked(t: String, hour: Int) = Span(t, work + hour * 3_600_000L, work + hour * 3_600_000L + 600_000)

  private def outstanding(server: TestServer): Future[Outstanding]                        =
    server(BillingRpc.Outstanding).map(r => Outstanding.decode(WireJs.fromJs(r)).get)
  private def history(server: TestServer, client: Option[String]): Future[History] =
    server(BillingRpc.History(client, None, None)).map(r => History.decode(WireJs.fromJs(r)).get)

  private def project(id: String, billing: String, rate: js.UndefOr[Double], tasks: js.Dynamic*) =
    js.Dynamic.literal(
      "project_id"   -> id,
      "status"       -> "active",
      "billing_type" -> billing,
      "rate"         -> rate,
      "tasks"        -> js.Array(tasks*)
    )
  private def task(id: String, rate: Double)                                              = js.Dynamic.literal("task_id" -> id, "rate" -> rate)
  private def recurring(id: String, status: String, next: String, projects: String*)      =
    js.Dynamic.literal(
      "recurring_invoice_id" -> id,
      "status"               -> status,
      "next_invoice_date"    -> next,
      "last_modified_time"   -> "1",
      "project_details"      -> js.Array(projects.map(p => js.Dynamic.literal("project_id" -> p))*)
    )

  test("time in Zoho and time about to go there get the rate of their project, or of their task where each has its own") {
    val zoho = FakeZoho()
    zoho.projects = Vector(
      project("1", "based_on_task_hours", js.undefined, task("2", 150), task("free", 0)),
      project("9", "based_on_project_hours", 100.0),
      project("8", "based_on_staff_hours", js.undefined)
    )
    zoho.unbilled = for (project, task) <- Vector("1" -> "2", "1" -> "free", "9" -> "2", "8" -> "2") yield js.Dynamic.literal(
      "customer_id" -> "3", "customer_name" -> "Client", "project_id" -> project, "task_id" -> task, "log_date" -> "2026-11-02", "log_time" -> "01:00"
    )
    outstanding(TestServer(Vector(worked("thr_a", 0)), target)).map { o =>
      assertEquals(o.zoho.map(_.entries.map(_.worth.cents)), Right(Vector(Some(15_000L), Some(0L), Some(10_000L), None)))
      assertEquals(o.unsent.map((p, u) => p.worth(u.readyMs).cents), Vector(Some(2_500L)))
    }
  }

  test("only a recurring invoice that still runs, and is for the project, invoices its hours by itself, the soonest first") {
    val zoho = FakeZoho()
    zoho.projects = Vector(project("1", "based_on_task_hours", js.undefined, task("2", 150)))
    zoho.recurring = Vector(
      recurring("subscription", "active", "2026-11-03"),
      recurring("another", "active", "2026-11-04", "9"),
      recurring("stopped", "stopped", "2026-11-05", "1"),
      recurring("monthly", "active", "2026-12-01", "1"),
      recurring("weekly", "active", "2026-11-12", "1")
    )
    outstanding(TestServer(Vector(worked("thr_a", 0)), target))
      .map(o => assertEquals(o.unsent.map(_._1.terms.flatMap(_.invoicedOn)), Vector(Some("2026-11-12"))))
  }

  test("invoices keep what is left to pay apart from what they were for, and drafts apart from those sent") {
    val zoho = FakeZoho()
    zoho.invoices = for (status, day, project) <- Vector(("sent", "2026-11-01", "Site"), ("draft", "2026-11-09", "Site"), ("paid", "2026-10-01", "Site"), ("sent", "2026-11-08", ""))
    yield js.Dynamic.literal(
      "invoice_id" -> "7", "invoice_number" -> day, "status" -> status, "date" -> day, "due_date" -> day, "customer_id" -> "3",
      "customer_name" -> "Client", "project_name" -> project, "total" -> 100.5, "balance" -> 40.25, "exchange_rate" -> 2
    )
    outstanding(TestServer(Vector.empty, target)).map { o =>
      val open = o.zoho.toOption.get
      assertEquals(open.invoices.map(i => (i.day, i.totalCents, i.balanceCents, i.draft)), Vector(
        ("2026-11-01", 20_100L, 8_050L, false), ("2026-11-08", 20_100L, 8_050L, false), ("2026-11-09", 20_100L, 8_050L, true)
      ))
      assertEquals(open.lastInvoiced, Map("3" -> "2026-11-01"))
    }
  }

  test("when Zoho cannot be read, the time in bb still shows, without dollars") {
    val zoho = FakeZoho()
    zoho.invoices = Vector(js.Dynamic.literal("invoice_number" -> "1", "status" -> "sent"))
    outstanding(TestServer(Vector(worked("thr_a", 0)), target)).map { o =>
      assert(o.zoho.isLeft)
      assertEquals(o.clients.map(c => (c.client, c.ready.ms, c.ready.cents)), Vector((client, 600_000L, None)))
    }
  }

  test("a reply from Zoho without the list asked for is not taken for an empty list") {
    val zoho = FakeZoho()
    zoho.withoutLists = true
    outstanding(TestServer(Vector.empty, target)).map(o => assert(o.zoho.isLeft))
  }

  test("a subthread's time goes out from the thread above it, even through one nothing was recorded in") {
    val _      = FakeZoho()
    val server = TestServer(Vector(worked("thr_a", 0), worked("thr_c", 1)), target, parents = Map("thr_c" -> "thr_b", "thr_b" -> "thr_a"))
    outstanding(server).map(o => assertEquals(o.unsent.flatMap(_._2.ready.map(_.root)), Vector("thr_a", "thr_a")))
  }

  test("threads nobody has chosen for are asked about once, at the topmost of them, with the time of all") {
    val _      = FakeZoho()
    val server = TestServer(
      Vector(worked("thr_b", 0), worked("thr_c", 1), worked("thr_d", 1)),
      target,
      unchosen = Set("thr_a", "thr_b", "thr_c", "thr_d"),
      parents = Map("thr_c" -> "thr_b", "thr_b" -> "thr_a")
    )
    outstanding(server).map { o =>
      assertEquals(o.unchosen.map(t => (t.account.threadId, t.under)).toSet, Set(("thr_a", 2), ("thr_d", 0)))
      assertEquals(o.unchosenMs, 1_200_000L)
    }
  }

  test("everything sent or settled is in exactly one history: its client's, or that of no client") {
    val _      = FakeZoho()
    val server = TestServer(Vector(worked("thr_a", 0), worked("thr_b", 1)), target)
    for
      _      <- server(BillingRpc.SubmitEntries("thr_a", Confirmed(target, Set.empty, Vector(EntryToSend(Vector(worked("thr_a", 0)), "2026-11-02", 10, "Fixed it")))))
      _      <- server(BillingRpc.Settle("thr_b", Vector(worked("thr_b", 1))))
      _      <- server(BillingRpc.MarkUnbillable("thr_b"))
      past   <- outstanding(server).map(_.past)
      theirs <- history(server, Some("3"))
      nobody <- history(server, None)
    yield
      assertEquals(past, Set(Some(client), None))
      assertEquals((theirs.submissions.map(_.rootThreadId), theirs.sentMinutes), (Vector("thr_a"), 10L))
      assertEquals(nobody.submissions.map(_.rootThreadId), Vector("thr_b"))
  }
