package billingcore

class OutstandingTest extends munit.FunSuite:
  private val Day                                      = "2026-12-14"
  private def at(minutes: Int): Long                   = 1_000_000_000L + minutes * 60_000L
  private def moment(minutes: Int): Moment              = Moment(at(minutes), Day)
  private def key(from: Int, to: Int, threads: String*) = BlockKey(Day, at(from), at(to), threads.toSet)

  private val shop    = ZohoPlace("c1", "Acme", "Shop")
  private val site    = ZohoPlace("c1", "Acme", "Site")
  private val monthly = ZohoPlace("c1", "Acme", "")
  private val other   = ZohoPlace("c2", "Beta", "Shop")

  private val shared = key(10, 20, "a", "b")
  private val sample = Outstanding(
    today = "2026-12-21",
    noClient = Vector("Tools" -> Unsent(60_000, Map.empty, Some(moment(0)))),
    unsent = Vector(
      shop  -> Unsent(1_800_000, Map(shared -> 600_000L), Some(moment(5))),
      other -> Unsent(600_000, Map(shared -> 600_000L), Some(moment(3)))
    ),
    zoho = Right(ZohoOpen(
      Vector(UninvoicedEntry(site, "2026-12-01", 30), UninvoicedEntry(site, "2026-11-20", 15)),
      Vector(
        OpenInvoice(monthly, "INV-1", "2026-12-01", "2026-12-31", 6_500, draft = false),
        OpenInvoice(shop, "INV-2", "2026-12-10", "2026-12-10", 70_350, draft = false),
        OpenInvoice(shop, "INV-3", "2026-12-20", "2026-12-20", 10_000, draft = true)
      )
    ))
  )

  test("a client gathers its projects from bb and Zoho, and same-named projects of two clients stay apart"):
    assertEquals(sample.clients.map(c => c.name -> c.projects.map(_.name)), Vector("Acme" -> Vector("", "Shop", "Site"), "Beta" -> Vector("Shop")))
    val acme = sample.clients.head.projects.map(p => p.name -> p).toMap
    assertEquals(acme("Shop").zoho.map(z => (z.awaitedCents, z.drafts.map(_.number), z.minutes)), Right((70_350L, Vector("INV-3"), 0L)))
    assertEquals(acme("Site").zoho.map(_.minutes), Right(45L))
    assertEquals(acme("Site").unsent, Unsent.none)

  test("a stretch two clients share is counted once in the total"):
    assertEquals(sample.unsentTotal, Unsent(2_400_000, Map(shared -> 600_000L), Some(moment(3))))
    assertEquals(sample.unsentTotal.toDecideMs, 600_000L)

  test("an invoice is overdue the day after it was due, and a draft never is"):
    def due(day: String, draft: Boolean = false) = OpenInvoice(shop, "n", day, day, 1, draft).overdue("2026-12-21")
    assertEquals((due("2026-12-20"), due("2026-12-21"), due("2026-12-20", draft = true), due("")), (true, false, false, false))

  test("it survives the wire, with Zoho read or not, and a part that cannot be read is not dropped"):
    for o <- Vector(sample, sample.copy(zoho = Left("no connection"))) do assertEquals(Outstanding.decode(o.encode), Some(o))
    val broken = Wire.Obj(sample.encode.fields.map {
      case ("unsent", Wire.Arr(items)) => "unsent" -> Wire.Arr(items :+ Wire.obj("place" -> Wire.Str("?")))
      case field                       => field
    })
    assertEquals(Outstanding.decode(broken), None)

  test("each amount is as old as its own oldest work"):
    val u = Unsent(1_800_000, Map(shared -> 600_000L, key(2, 4, "a", "b") -> 120_000L), Some(moment(5)))
    assertEquals((u.toDecideSince, u.readySince, u.since), (Some(moment(2)), Some(moment(5)), Some(moment(2))))

  test("a client whose Zoho part could not be read still shows its time in bb"):
    assertEquals(sample.copy(zoho = Left("down")).clients.map(_.name), Vector("Acme", "Beta"))

  test("shared time still undecided is not ready, and is counted apart"):
    val recording = Vector(DayInterval(Day, "a", at(0), at(20)), DayInterval(Day, "b", at(10), at(20)))
    val books     = Books.of(Books.Sources(recording, Set.empty, Map.empty, Vector.empty, Coverage.empty, Vector.empty, Map.empty, Set("a", "b")))
    assertEquals(Unsent.of(books.plan(books.stretchesOf("a"))), Unsent(600_000, Map(shared -> 600_000L), Some(moment(0))))
