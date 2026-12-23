package billingcore

class HistoryTest extends munit.FunSuite:
  private val site                                                                         = ZohoTarget("1", "Site", "2", "Coding", "3", "Acme")
  private val app                                                                          = site.copy(projectId = "4", projectName = "App")
  private def day(d: Int)                                                                  = CivilDate(2026, 11, d)
  private def span(d: Int)                                                                 =
    SubmissionSpan("t", "Fix it", day(d).epochDay * Calendar.DayMs, day(d).epochDay * Calendar.DayMs + 60_000)
  private def entry(d: Int, minutes: Long)                                                 = SubmissionEntry(day(d).iso, Some(s"e$d"), minutes, "")
  private def made(id: String, at: Long, days: Vector[Int], to: Option[ZohoTarget], entries: SubmissionEntry*) =
    SubmissionRecord(id, "t", "Fix it", days.map(span), to, at, entries.toVector)
  private def of(all: Vector[SubmissionRecord], from: Option[Int] = None, to: Option[Int] = None) =
    History.of("Acme", all, from.map(day), to.map(day), Calendar.Utc, "UTC")

  test("a range counts only the entries on its days, of a send that reaches past it too"):
    val h = of(Vector(made("a", 1, Vector(2, 3), Some(site), entry(2, 60), entry(3, 30))), from = Some(3), to = Some(5))
    assertEquals((h.submissions.map(_.id), h.sentMinutes), (Vector("a"), 30L))
    assertEquals(h.report, "# Acme: 2026-11-03 to 2026-11-05\n\nTotal: 30m\n\n- Fix it (Site / Coding): 30m on 2026-11-03")

  test("what was settled, and a send that Zoho never answered, are found by the days they cover"):
    val settled = made("settled", 1, Vector(4), None)
    val lost    = made("lost", 2, Vector(4), Some(site))
    val all     = Vector(settled, lost, made("elsewhen", 3, Vector(9), None))
    assertEquals(of(all, from = Some(4), to = Some(4)).submissions.map(_.id), Vector("lost", "settled"))
    assertEquals(of(all).submissions.map(_.id), Vector("elsewhen", "lost", "settled"))

  test("one thread's time in two Zoho projects is reported apart"):
    val h = of(Vector(made("a", 1, Vector(2), Some(site), entry(2, 60)), made("b", 2, Vector(2), Some(app), entry(2, 15))))
    assertEquals(h.report.linesIterator.filter(_.startsWith("- ")).toSet, Set("- Fix it (Site / Coding): 1h 00m on 2026-11-02", "- Fix it (App / Coding): 15m on 2026-11-02"))

  test("it survives the wire"):
    val h = of(Vector(made("a", 1, Vector(2), Some(site), entry(2, 60)), made("b", 2, Vector(2), None)))
    assertEquals(History.decode(h.encode), Some(h))
