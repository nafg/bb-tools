package billingcore

/** A customer in Zoho. */
final case class Client(id: String, name: String)

/** A length of time and what it comes to at its hourly rate. It is exact, and rounded only when it is put in words, so a
  * sum is not off by the rounding of its parts. `unpricedMs` is how much of `ms` has no known rate, and so no part in
  * the money; `centMs` is the rest's milliseconds, each times its cents an hour.
  */
final case class Worth(ms: Long, centMs: Long, unpricedMs: Long):
  def +(other: Worth): Worth = Worth(ms + other.ms, centMs + other.centMs, unpricedMs + other.unpricedMs)

  /** None when none of it has a rate. */
  def cents: Option[Long] = Option.when(ms > unpricedMs)(math.round(centMs / 3_600_000.0))

object Worth:
  val nothing: Worth = Worth(0, 0, 0)

  def of(ms: Long, centsPerHour: Option[Long]): Worth =
    centsPerHour.fold(Worth(ms, 0, ms))(rate => Worth(ms, ms * rate, 0))

  def sum(parts: Iterable[Worth]): Worth = parts.foldLeft(nothing)(_ + _)

/** How time in a Zoho project and task becomes money: what an hour costs, where Zoho has one rate for it, and the local
  * day Zoho next invoices the project's hours by itself. With no such day, they are invoiced by hand.
  */
final case class ZohoTerms(centsPerHour: Option[Long], invoicedOn: Option[String])

/** A client's Zoho project, for one task's terms: `terms` is empty while Zoho cannot be read. */
final case class ZohoPlace(client: Client, project: String, terms: Option[ZohoTerms]):
  def worth(ms: Long): Worth = Worth.of(ms, terms.flatMap(_.centsPerHour))

/** A moment and its local day. */
final case class Moment(at: Long, day: String)

/** A stretch that a send can take as it is, `ms` of it its thread's own. `root` is the thread whose ledger it goes out
  * from (see [[Mapping.billingRoot]]).
  */
final case class ReadyStretch(id: StretchId, day: String, ms: Long, root: String, rootTitle: String)

/** Recorded client time not sent to Zoho: what is `ready`, the shared stretches still `toDecide`, each with how much of
  * it is undecided, and `waitingMs`, the threads' own time that cannot be sent until those around it are decided.
  */
final case class Unsent(ready: Vector[ReadyStretch], waitingMs: Long, toDecide: Map[BlockKey, Long]):
  def readyMs: Long    = ready.map(_.ms).sum
  def isEmpty: Boolean = ready.isEmpty && waitingMs == 0 && toDecide.isEmpty

object Unsent:
  /** Where the unbilled stretches among `stretches`, all client time, stand. `rootOf` gives a thread's billing root and
    * its title.
    */
  def of(books: Books, stretches: Vector[LedgerStretch], rootOf: String => (String, String)): Unsent =
    val unbilled         = stretches.filter(_.state == StretchState.Unbilled)
    val (waiting, ready) = unbilled.partition(l => books.sharedWith(Seq(l)).exists(_.toDecide))
    Unsent(
      ready.filter(_.ownMs > 0).map { l =>
        val (root, title) = rootOf(l.window.threadId)
        ReadyStretch(l.id, l.window.day, l.ownMs, root, title)
      },
      waiting.map(_.ownMs).sum,
      books.sharedWith(waiting).filter(_.toDecide).map(b => b.key -> b.undecidedMs).toMap
    )

/** A thread nobody has said is client work or not, and the `under` threads below it that wait on the same choice. `ownMs`
  * is their unbilled time alone, and `shared` what they shared with other such threads, by the stretch: a stretch can be
  * under two of them.
  */
final case class UnchosenThread(account: ThreadAccount, under: Int, ownMs: Long, shared: Map[BlockKey, Long], since: Moment):
  def ms: Long = ownMs + shared.values.sum

/** Time logged in Zoho that is on no invoice. `day` is its local day. */
final case class UninvoicedEntry(place: ZohoPlace, day: String, minutes: Long, notes: String):
  def worth: Worth = place.worth(minutes * 60_000)

/** An invoice not paid in full, in the organization's own currency: `balanceCents` is what is left to pay. `project` is
  * empty for what is invoiced outside any, such as a subscription. A `draft` was never sent to the client. `url` opens it
  * in Zoho Books.
  */
final case class OpenInvoice(
  client: Client,
  project: String,
  number: String,
  url: String,
  day: String,
  dueDay: String,
  totalCents: Long,
  balanceCents: Long,
  draft: Boolean):
  def overdue(today: String): Boolean = !draft && dueDay.nonEmpty && dueDay < today
  def partPaid: Boolean               = balanceCents < totalCents

/** What Zoho holds that is not money yet. `lastInvoiced` is the day of each client's latest invoice for a project, by
  * the client's id; a client whose latest is old may not be in it.
  */
final case class ZohoOpen(entries: Vector[UninvoicedEntry], invoices: Vector[OpenInvoice], lastInvoiced: Map[String, String])

/** Everything worked or invoiced and not paid for. `zoho` is why Zoho could not be read when it could not: never taken for
  * nothing outstanding there. `past` is who has something sent or settled before: a client, or none for what was settled
  * in a thread that bills to nobody.
  */
final case class Outstanding(
  today: String,
  timeZone: String,
  unchosen: Vector[UnchosenThread],
  unsent: Vector[(ZohoPlace, Unsent)],
  zoho: Either[String, ZohoOpen],
  past: Set[Option[Client]]):
  import Outstanding.*

  /** Every client with something outstanding that is not [[old]], those with the most time waiting on the user first. */
  val clients: Vector[OfClient] =
    val entries  = open.entries.filterNot(isOld)
    val invoices = open.invoices.filterNot(i => overAYearOld(i.day))
    val all      = unsent.map(_._1.client) ++ entries.map(_.place.client) ++ invoices.map(_.client)
    all.distinctBy(_.id).map(c =>
      OfClient(
        c,
        unsent.filter(_._1.client.id == c.id),
        entries.filter(_.place.client.id == c.id),
        invoices.filter(_.client.id == c.id),
        open.lastInvoiced.get(c.id)
      )
    ).sortBy(c => (-c.yoursMs, -c.unpaidCents, c.client.name))

  /** What was invoiced over a year ago and not paid, and what was worked over a year ago and nobody will invoice unless
    * the user does.
    */
  val old: ZohoOpen = ZohoOpen(open.entries.filter(isOld), open.invoices.filter(i => overAYearOld(i.day)), Map.empty)

  /** The clients not among [[clients]] that something was sent or settled for before. */
  def others: Vector[Client] = past.flatten.filterNot(p => clients.exists(_.client.id == p.id)).toVector.sortBy(_.name)

  def toSend: Worth     = Worth.sum(clients.map(_.ready))
  def toInvoice: Worth  = Worth.sum(clients.map(_.toInvoice.worth))
  def unpaidCents: Long = clients.map(_.unpaidCents).sum

  /** The time of the unchosen threads; a stretch two of them share counts once. */
  def unchosenMs: Long = msOf(unchosen)

  private def open: ZohoOpen                   = zoho.getOrElse(ZohoOpen(Vector.empty, Vector.empty, Map.empty))
  private def overAYearOld(day: String)        = CivilDate.parseOption(today).exists(t => day < t.copy(year = t.year - 1).iso)
  private def isOld(entry: UninvoicedEntry)    = overAYearOld(entry.day) && entry.place.terms.forall(_.invoicedOn.isEmpty)

  def encode: Wire.Obj =
    Wire.obj(
      "today"    -> Wire.Str(today),
      "timeZone" -> Wire.Str(timeZone),
      "unchosen" -> Wire.Arr(unchosen.map(t =>
        Wire.obj(
          "account" -> t.account.encode,
          "under"   -> num(t.under),
          "ownMs"   -> num(t.ownMs),
          "shared"  -> encodeShared(t.shared),
          "since"   -> Wire.obj("at" -> num(t.since.at), "day" -> Wire.Str(t.since.day))
        )
      )),
      "unsent"   -> Wire.Arr(unsent.map((p, u) =>
        Wire.obj(
          "place"     -> encodePlace(p),
          "ready"     -> Wire.Arr(u.ready.map(s =>
            Wire.obj(
              "stretch"   -> Wire.Str(s.id.text),
              "day"       -> Wire.Str(s.day),
              "ms"        -> num(s.ms),
              "root"      -> Wire.Str(s.root),
              "rootTitle" -> Wire.Str(s.rootTitle)
            )
          )),
          "waitingMs" -> num(u.waitingMs),
          "toDecide"  -> encodeShared(u.toDecide)
        )
      )),
      "past"     -> Wire.Arr(past.toVector.sortBy(_.map(_.id)).map(c => Wire.opt(c.map(encodeClient)))),
      zoho match
        case Left(error) => "zohoError" -> Wire.Str(error)
        case Right(open) =>
          "zoho" -> Wire.obj(
            "entries"      -> Wire.Arr(open.entries.map(e =>
              Wire.obj("place" -> encodePlace(e.place), "day" -> Wire.Str(e.day), "minutes" -> num(e.minutes), "notes" -> Wire.Str(e.notes))
            )),
            "invoices"     -> Wire.Arr(open.invoices.map(i =>
              Wire.obj(
                "client"       -> encodeClient(i.client),
                "project"      -> Wire.Str(i.project),
                "number"       -> Wire.Str(i.number),
                "url"          -> Wire.Str(i.url),
                "day"          -> Wire.Str(i.day),
                "dueDay"       -> Wire.Str(i.dueDay),
                "totalCents"   -> num(i.totalCents),
                "balanceCents" -> num(i.balanceCents),
                "draft"        -> Wire.Bool(i.draft)
              )
            )),
            "lastInvoiced" -> Wire.Obj(open.lastInvoiced.toVector.sorted.map((id, day) => id -> Wire.Str(day)))
          )
    )

object Outstanding:
  /** A client's part: what is the user's to do, and what is on its way without them. */
  final case class OfClient(
    client: Client,
    unsent: Vector[(ZohoPlace, Unsent)],
    entries: Vector[UninvoicedEntry],
    invoices: Vector[OpenInvoice],
    /** The day of the latest invoice for a project, if it is known. */
    lastInvoiced: Option[String]):
    private val (byZoho, byHand) = entries.partition(_.place.terms.exists(_.invoicedOn.nonEmpty))

    // The user's to do.
    def ready: Worth                   = Worth.sum(unsent.map((p, u) => p.worth(u.readyMs)))
    def waitingMs: Long                = unsent.map(_._2.waitingMs).sum
    val toDecide: Map[BlockKey, Long]  = unsent.flatMap(_._2.toDecide).toMap
    def toInvoice: Entries             = Entries(byHand)
    def drafts: Vector[OpenInvoice]    = invoices.filter(_.draft)

    // On its way.
    /** The time Zoho will invoice by itself, by the day it will. */
    def automatic: Vector[(String, Entries)] =
      byZoho.groupBy(_.place.terms.flatMap(_.invoicedOn).get).toVector.sortBy(_._1).map((day, es) => day -> Entries(es))
    def unpaid: Vector[OpenInvoice]    = invoices.filterNot(_.draft).sortBy(_.day)
    def unpaidCents: Long              = unpaid.map(_.balanceCents).sum

    /** The day Zoho next invoices by itself the time that is ready to send, once it is sent. */
    def readyInvoicedOn: Option[String] =
      unsent.filter(_._2.ready.nonEmpty).flatMap(_._1.terms).flatMap(_.invoicedOn).minOption

    /** How much time waits on the user. */
    def yoursMs: Long = ready.ms + waitingMs + toDecide.values.sum + toInvoice.worth.ms

  final case class Entries(all: Vector[UninvoicedEntry]):
    def worth: Worth                                      = Worth.sum(all.map(_.worth))
    def byDay: Vector[(String, Vector[UninvoicedEntry])] = all.groupBy(_.day).toVector.sortBy(_._1).reverse

  /** The time of `threads` together. */
  def msOf(threads: Vector[UnchosenThread]): Long = threads.map(_.ownMs).sum + threads.flatMap(_.shared).toMap.values.sum

  private def num(n: Long): Wire                          = Wire.Num(n.toDouble)
  private def encodeClient(c: Client): Wire               = Wire.obj("id" -> Wire.Str(c.id), "name" -> Wire.Str(c.name))
  private def encodeShared(ms: Map[BlockKey, Long]): Wire = Wire.Obj(ms.toVector.map((k, v) => k.text -> num(v)).sortBy(_._1))
  private def encodePlace(p: ZohoPlace): Wire             =
    Wire.obj(
      "client"  -> encodeClient(p.client),
      "project" -> Wire.Str(p.project),
      "terms"   -> Wire.opt(p.terms.map(t =>
        Wire.obj("centsPerHour" -> Wire.opt(t.centsPerHour.map(num)), "invoicedOn" -> Wire.opt(t.invoicedOn.map(Wire.Str(_))))
      ))
    )

  /** None when any part cannot be read: a part left out would read as nothing outstanding. */
  def decode(value: Wire): Option[Outstanding] =
    def str(v: Wire, name: String)                              = v.field(name).flatMap(_.asStr)
    def long(v: Wire, name: String)                             = v.field(name).flatMap(_.asNum).map(_.toLong)
    def all[A](items: Vector[Option[A]]): Option[Vector[A]]     = Option.when(items.forall(_.isDefined))(items.flatten)
    def each[A](v: Wire, name: String)(read: Wire => Option[A]) = v.field(name).flatMap(_.asArr).flatMap(items => all(items.map(read)))
    // Absent is one thing, and there but unreadable another.
    def ifAny[A](v: Option[Wire])(read: Wire => Option[A])      = v.fold(Some(None))(read(_).map(Some(_)))
    def client(v: Wire)                                         = str(v, "id").zip(str(v, "name")).map(Client(_, _))
    def shared(v: Wire, name: String)                           =
      v.field(name).flatMap(_.asObj).flatMap(ks => all(ks.map((k, ms) => BlockKey.parse(k).zip(ms.asNum.map(_.toLong))))).map(_.toMap)
    def terms(v: Wire)                                          =
      for rate <- ifAny(v.field("centsPerHour"))(_.asNum.map(_.toLong)); on <- ifAny(v.field("invoicedOn"))(_.asStr) yield ZohoTerms(rate, on)
    def place(v: Wire)                                          =
      for c <- v.field("client").flatMap(client); project <- str(v, "project"); t <- ifAny(v.field("terms"))(terms) yield ZohoPlace(c, project, t)
    def ready(v: Wire)                                          =
      for
        id   <- str(v, "stretch").flatMap(StretchId.parse); day <- str(v, "day"); ms <- long(v, "ms")
        root <- str(v, "root"); title                           <- str(v, "rootTitle")
      yield ReadyStretch(id, day, ms, root, title)
    def unsent(v: Wire)                                         =
      for
        p        <- v.field("place").flatMap(place); stretches <- each(v, "ready")(ready); waiting <- long(v, "waitingMs")
        toDecide <- shared(v, "toDecide")
      yield p -> Unsent(stretches, waiting, toDecide)
    def unchosen(v: Wire)                                       =
      for
        account <- v.field("account").flatMap(ThreadAccount.decode); under <- long(v, "under"); own <- long(v, "ownMs")
        with_   <- shared(v, "shared")
        since   <- v.field("since").flatMap(s => long(s, "at").zip(str(s, "day")).map(Moment(_, _)))
      yield UnchosenThread(account, under.toInt, own, with_, since)
    def entry(v: Wire)                                          =
      for p <- v.field("place").flatMap(place); day <- str(v, "day"); minutes <- long(v, "minutes"); notes <- str(v, "notes")
      yield UninvoicedEntry(p, day, minutes, notes)
    def invoice(v: Wire)                                        =
      for
        c       <- v.field("client").flatMap(client); project <- str(v, "project"); number <- str(v, "number"); url <- str(v, "url")
        day     <- str(v, "day"); due                         <- str(v, "dueDay"); total   <- long(v, "totalCents")
        balance <- long(v, "balanceCents"); draft             <- v.field("draft").flatMap(_.asBool)
      yield OpenInvoice(c, project, number, url, day, due, total, balance, draft)
    def open(v: Wire)                                           =
      for
        entries  <- each(v, "entries")(entry); invoices <- each(v, "invoices")(invoice)
        invoiced <- v.field("lastInvoiced").flatMap(_.asObj).flatMap(cs => all(cs.map((id, day) => day.asStr.map(id -> _))))
      yield ZohoOpen(entries, invoices, invoiced.toMap)
    for
      today    <- str(value, "today")
      zone     <- str(value, "timeZone")
      threads  <- each(value, "unchosen")(unchosen)
      own      <- each(value, "unsent")(unsent)
      past     <- each(value, "past")(c => ifAny(Option.when(c != Wire.Null)(c))(client))
      zoho     <- str(value, "zohoError").map(Left(_)).orElse(value.field("zoho").flatMap(open).map(Right(_)))
    yield Outstanding(today, zone, threads, own, zoho, past.toSet)
