package billingcore

class OutstandingTest extends munit.FunSuite:
  private val Day                                       = "2026-12-14"
  private val Today                                     = "2026-12-21"
  private val hour                                      = 3_600_000L
  private def at(minutes: Int): Long                    = 1_000_000_000L + minutes * 60_000L
  private def key(from: Int, to: Int, threads: String*) = BlockKey(Day, at(from), at(to), threads.toSet)

  private val acme    = Client("c1", "Acme")
  private val beta    = Client("c2", "Beta")
  private val byHand  = Some(ZohoTerms(Some(15_000), invoicedOn = None))
  private val shop    = ZohoPlace(acme, "Shop", byHand)
  private val support = ZohoPlace(acme, "Support", Some(ZohoTerms(Some(10_000), invoicedOn = Some("2026-12-24"))))
  private val other   = ZohoPlace(beta, "Shop", Some(ZohoTerms(None, None)))

  private val shared = key(10, 20, "a", "b")

  private def ready(ms: Long)                                                            =
    Vector(ReadyStretch(StretchId("a", at(0)), Day, ms, "root", "Fix the shop"))
  private def entry(place: ZohoPlace, day: String, minutes: Long)                        = UninvoicedEntry(place, day, minutes, "Fixed it")
  private def invoice(client: Client, day: String, cents: Long, draft: Boolean = false) =
    OpenInvoice(client, "Shop", s"INV-$day", "https://zoho.example/1", day, day, cents + 100, cents, draft)
  private def thread(id: String)                                                         =
    ThreadAccount(id, id, "p", "Tools", None, 0L, None, Resolved.Unchosen, Ledger.totals(Vector.empty), 0, None, None)

  private val sample = Outstanding(
    Today,
    "America/New_York",
    unchosen = Vector(UnchosenThread(thread("x"), 2, 60_000, Map(key(30, 40, "x", "y") -> 600_000L), Moment(at(0), Day))),
    unsent = Vector(
      support -> Unsent(ready(hour / 2), 120_000, Map(shared -> 600_000L)),
      other   -> Unsent(ready(hour / 6), 0, Map(shared -> 600_000L))
    ),
    zoho = Right(ZohoOpen(
      Vector(entry(shop, "2026-12-01", 30), entry(support, "2026-12-18", 60), entry(shop, "2025-12-20", 45), entry(support, "2025-12-01", 15)),
      Vector(invoice(acme, "2026-12-10", 70_350), invoice(acme, "2026-12-20", 10_000, draft = true), invoice(beta, "2022-01-01", 6_500)),
      Map("c1" -> "2026-11-30")
    )),
    past = Set(Some(acme), Some(Client("c3", "Gamma")), None)
  )

  test("dollars are rounded once, from the whole time, and time with no known rate is said to have none"):
    val twentySeconds = Worth.of(20_000, Some(15_000))
    assertEquals(Worth.sum(Vector.fill(180)(twentySeconds)).cents, Some(15_000L))
    val partly = Worth.of(hour, Some(15_000)) + Worth.of(hour / 2, None)
    assertEquals(Words.money(partly, Words.wholeDollars), Some("$150, and 30m with no rate"))
    assertEquals(Words.money(Worth.of(hour, None), Words.wholeDollars), None)
    assertEquals(Worth.of(hour, Some(0)).cents, Some(0L))
    assertEquals(Vector(0L, 49L, 50L, 116_379L).map(Words.wholeDollars), Vector("$0", "under $1", "$1", "$1,164"))

  test("time that Zoho invoices by itself is on its way, and time it does not is the user's to invoice"):
    val c = sample.clients.find(_.client == acme).get
    assertEquals(c.toInvoice.all.map(_.day), Vector("2026-12-01"))
    assertEquals(c.automatic.map((day, es) => day -> es.all.map(_.day)), Vector("2026-12-24" -> Vector("2026-12-18", "2025-12-01")))
    assertEquals((c.unpaid.map(_.balanceCents), c.drafts.map(_.balanceCents)), (Vector(70_350L), Vector(10_000L)))
    assertEquals(c.readyInvoicedOn, Some("2026-12-24"))

  test("what is over a year old and nobody will invoice, or was never paid, is apart from the rest and in no total"):
    assertEquals(sample.old.entries.map(_.day), Vector("2025-12-20"))
    assertEquals(sample.old.invoices.map(_.day), Vector("2022-01-01"))
    assertEquals((sample.toInvoice.cents, sample.unpaidCents), (Some(7_500L), 70_350L))

  test("every client is reachable: with something outstanding, or only with something sent before"):
    assertEquals((sample.clients.map(_.client), sample.others.map(_.name)), (Vector(acme, beta), Vector("Gamma")))
    val down = sample.copy(zoho = Left("no connection"))
    assertEquals(down.clients.map(_.client).toSet, Set(acme, beta))

  test("the client with the most time waiting on the user is first, not the one with the most on its way"):
    val waits = Outstanding(
      Today, "UTC", Vector.empty, Vector(other -> Unsent(ready(hour), 0, Map.empty)),
      Right(ZohoOpen(Vector(entry(support, "2026-12-18", 600)), Vector(invoice(acme, "2026-12-10", 900_000)), Map.empty)), Set.empty
    )
    assertEquals(waits.clients.map(_.client), Vector(beta, acme))

  test("a stretch that two unchosen threads share counts once in their total"):
    val twice = sample.copy(unchosen = sample.unchosen :+ sample.unchosen.head.copy(account = thread("y"), ownMs = 0))
    assertEquals(twice.unchosenMs, 660_000L)

  test("an invoice is overdue the day after it was due, and a draft never is"):
    def due(day: String, draft: Boolean = false) = invoice(acme, day, 1, draft).overdue(Today)
    assertEquals((due("2026-12-20"), due("2026-12-21"), due("2026-12-20", draft = true), due("")), (true, false, false, false))

  test("it survives the wire, with Zoho read or not, and a part that cannot be read is not dropped"):
    for o <- Vector(sample, sample.copy(zoho = Left("no connection"), unsent = Vector(shop.copy(terms = None) -> Unsent(ready(5), 0, Map.empty)))) do
      assertEquals(Outstanding.decode(o.encode), Some(o))
    def broken(field: String) = Wire.Obj(sample.encode.fields.map {
      case (`field`, Wire.Arr(items)) => field -> Wire.Arr(items :+ Wire.obj("place" -> Wire.Str("?")))
      case other                      => other
    })
    for field <- Vector("unsent", "unchosen", "past") do assertEquals(Outstanding.decode(broken(field)), None, field)

  test("time cut into by an undecided shared stretch cannot be sent yet, and is counted rather than lost"):
    val recording = Vector(DayInterval(Day, "a", at(0), at(20)), DayInterval(Day, "b", at(10), at(20)), DayInterval(Day, "a", at(60), at(90)))
    val books     = Books.of(Books.Sources(recording, Set.empty, Map.empty, Vector.empty, Coverage.empty, Vector.empty, Map.empty, Set("a", "b")))
    assertEquals(
      Unsent.of(books, books.stretchesOf("a"), _ => ("root", "Fix the shop")),
      Unsent(Vector(ReadyStretch(StretchId("a", at(60)), Day, 30 * 60_000L, "root", "Fix the shop")), 600_000, Map(shared -> 600_000L))
    )

  test("the advice on when to send names the night before Zoho invoices, and is not given once the day has come"):
    assertEquals(Words.sendBy("2026-12-24", Today), Some("Send by Wednesday night for Thursday's invoice"))
    assertEquals(Words.sendBy("2026-12-22", Today), Some("Send tonight for tomorrow's invoice"))
    assertEquals(Words.sendBy("2027-01-01", Today), Some("Send by Dec 31 for the invoice of Jan 1, 2027"))
    assertEquals(Words.sendBy(Today, Today), None)
