package billingcore

import munit.FunSuite

class BillingRpcTest extends FunSuite:
  private val key = BlockKey("2026-10-26", 1000L, 2000L, Set("a", "b"))

  /** One request per method: what the page sends. */
  private val samples: Vector[BillingRpc[?]] = Vector(
    BillingRpc.Overview(1_700_000_000_000L),
    BillingRpc.SessionScreen(None),
    BillingRpc.SessionScreen(Some(1_700_000_000_000L)),
    BillingRpc.SharedToDecide("thr_1"),
    BillingRpc.Draft("thr_1", subthreads = true, DraftPick.These(Set(StretchId("thr_1", 5L), StretchId("thr_2", 9L)))),
    BillingRpc.Draft("thr_1", subthreads = true, DraftPick.These(Set.empty)),
    BillingRpc.Summarize("thr_1", subthreads = true, DraftPick.AllUnbilled),
    BillingRpc.SetExcluded(Vector(Span("thr_1", 1000L, 2000L), Span("thr_1", 3000L, 4000L)), excluded = false),
    BillingRpc.SetNotes("thr_1", CivilDate(2026, 10, 26), Some("notes")),
    BillingRpc.SetNotes("thr_1", CivilDate(2026, 10, 26), None),
    BillingRpc.Decide(Vector(
      Decision(key, Some(Allocation.Portions(Map("a" -> 600_000L), nobodyMs = 1_000L))),
      Decision(key, Some(Allocation.WholeTo("a"))),
      Decision(key, Some(Allocation.Nobody)),
      Decision(key, None),
      Decision(key, Some(Allocation.WholeTo("b")), Some(SeenDivision(Map("a" -> 400L), nobodyMs = 100L))),
      Decision(key, None, Some(SeenDivision(Map.empty, nobodyMs = 0L)))
    )),
    BillingRpc.Settle("thr_1", Vector(Span("thr_1", 5L, 9L), Span("thr_2", 9L, 12L))),
    BillingRpc.PrepareEntries("thr_1", subthreads = true, DraftPick.These(Set(StretchId("thr_1", 5L)))),
    BillingRpc.SubmitEntries(
      "thr_1",
      Confirmed(
        ZohoTarget("p1", "Project", "t1", "Task", "c1", "Customer"),
        seenInZoho = Set("te1", "te2"),
        Vector(
          EntryToSend(Vector(Span("thr_1", 5L, 9L), Span("thr_2", 9L, 12L)), "2026-10-26", 12, "Fixed printing."),
          EntryToSend(Vector(Span("thr_1", 20L, 21L)), "2026-10-27", 0, "Added search.")
        )
      )
    ),
    BillingRpc.Undo("sub_1"),
    BillingRpc.Audit("sub_1"),
    BillingRpc.Submissions,
    BillingRpc.Catalog(refresh = true),
    BillingRpc.Mapping("thr_1"),
    BillingRpc.Assign("thr_1", "p1", "t1"),
    BillingRpc.MarkUnbillable("thr_1"),
    BillingRpc.ClearMapping("thr_1"),
    BillingRpc.ProjectMappings,
    BillingRpc.SetProjectMapping("proj_1", Vector(ProjectZoho("p1", "t1"), ProjectZoho("p2", "t2"))),
    BillingRpc.SetProjectNotClientWork("proj_1", notClientWork = true),
    BillingRpc.History(Some("c1"), Some(CivilDate(2026, 10, 1)), Some(CivilDate(2026, 10, 31))),
    BillingRpc.History(None, None, None),
    BillingRpc.Outstanding
  )

  test("every request survives the wire"):
    samples.foreach(rpc => assertEquals(BillingRpc.decode(rpc.method, rpc.encode), Right(rpc), rpc.toString))

  test("a decision that cannot be read is refused, never taken for one that opens the stretch again"):
    val asked = Wire.obj("decisions" -> Wire.Arr(Vector(Wire.obj("key" -> Wire.Str(key.text), "allocation" -> Wire.Str("wholeTo a")))))
    assert(BillingRpc.decode("decide", asked).isLeft)

  test("every registered method has a request, and every request a registered method"):
    assertEquals(samples.map(_.method).distinct.sorted, BillingRpc.methods.sorted)

  test("every event survives the wire"):
    Vector(
      BillingEvent.Changed(Vector(
        Change.Decided(BlockKey("2026-10-19", 1L, 2L, Set("a", "b"))),
        Change.LeftOut("a"),
        Change.Submitted(Set("a", "b")),
        Change.NotesEdited("a"),
        Change.Summarized(Set("a")),
        Change.BillsTo,
        Change.ZohoHandEntries("p1"),
        Change.Archived("a"),
        Change.Restarted
      )),
      BillingEvent.SummariesWritten("thr_1"),
      BillingEvent.SummariesFailed("thr_1", "no model")
    ).foreach(e => assertEquals(BillingEvent.decode(e.encode), Some(e)))

  test("a missing thread id is refused by name"):
    assertEquals(BillingRpc.decode("draft", Wire.obj("pick" -> Wire.Str("all"))), Left("threadId is required"))

  test("leaving out something that names no stretch is refused, as it would leave nothing out"):
    assert(BillingRpc.decode("setExcluded", Wire.obj("windowKeys" -> Wire.strings(Vector("thr_1|1000")))).isLeft)
    assertEquals(Span.parse(Span("thr_1", 1000L, 2000L).key), Some(Span("thr_1", 1000L, 2000L)))
    assertEquals(Span("thr_1", 1000L, 2000L).key, activitycore.Window("thr_1", "2026-10-26", 1000L, 2000L).key)

  test("a date that cannot be read is refused, never taken for no limit"):
    assert(BillingRpc.decode("history", Wire.obj("clientId" -> Wire.Str("c1"), "from" -> Wire.Str("last week"))).isLeft)

  test("an unknown method is refused"):
    assertEquals(BillingRpc.decode("plan", Wire.obj()), Left("unknown method plan"))
