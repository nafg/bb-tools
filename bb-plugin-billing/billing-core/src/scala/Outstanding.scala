package billingcore

/** A customer's Zoho project, as Zoho names both on time entries and invoices. `project` is empty for what a customer
  * is invoiced outside any project, such as a subscription.
  */
final case class ZohoPlace(customerId: String, customerName: String, project: String)

/** A moment and its local day. */
final case class Moment(at: Long, day: String)

/** Recorded time not sent to Zoho: `readyMs`, whose it is being settled, and the shared stretches still `toDecide`,
  * each with how much of it is undecided. `readySince` is the first work of the oldest day with time ready.
  */
final case class Unsent(readyMs: Long, toDecide: Map[BlockKey, Long], readySince: Option[Moment]):
  def toDecideSince: Option[Moment] = toDecide.keys.minByOption(_.start).map(k => Moment(k.start, k.day))
  def since: Option[Moment]         = (readySince ++ toDecideSince).minByOption(_.at)
  def toDecideMs: Long = toDecide.values.sum
  def isEmpty: Boolean = readyMs == 0 && toDecide.isEmpty

  /** Both together; a shared stretch in both counts once. */
  def +(other: Unsent): Unsent =
    Unsent(readyMs + other.readyMs, toDecide ++ other.toDecide, (readySince ++ other.readySince).minByOption(_.at))

object Unsent:
  val none: Unsent = Unsent(0, Map.empty, None)

  /** What sending everything in `plan` would bill, and what must be decided first. */
  def of(plan: SubmissionPlan): Unsent =
    Unsent(
      plan.totalMs,
      plan.undecided.map(b => b.key -> b.undecidedMs).toMap,
      plan.windows.filter(w => plan.totalsByDay.contains(w.day)).minByOption(_.start).map(w => Moment(w.start, w.day))
    )

/** Time logged in Zoho that is on no invoice. `day` is its local day. */
final case class UninvoicedEntry(place: ZohoPlace, day: String, minutes: Long)

/** An invoice not paid in full. `balanceCents` is what is left to pay, in the organization's own currency; a `draft` was
  * never sent to the customer.
  */
final case class OpenInvoice(place: ZohoPlace, number: String, day: String, dueDay: String, balanceCents: Long, draft: Boolean):
  def overdue(today: String): Boolean = !draft && dueDay.nonEmpty && dueDay < today

/** What Zoho holds that is not money yet. */
final case class ZohoOpen(entries: Vector[UninvoicedEntry], invoices: Vector[OpenInvoice]):
  def minutes: Long                   = entries.map(_.minutes).sum
  def drafts: Vector[OpenInvoice]     = invoices.filter(_.draft)
  def awaited: Vector[OpenInvoice]    = invoices.filterNot(_.draft)
  def awaitedCents: Long              = awaited.map(_.balanceCents).sum
  def at(place: ZohoPlace): ZohoOpen  = ZohoOpen(entries.filter(e => same(e.place, place)), invoices.filter(i => same(i.place, place)))
  def places: Vector[ZohoPlace]       = entries.map(_.place) ++ invoices.map(_.place)
  private def same(a: ZohoPlace, b: ZohoPlace) = a.customerId == b.customerId && a.project == b.project

/** Everything worked or invoiced and not paid for, from recorded time to unpaid invoice. `noClient` is the time of
  * threads nobody has said are client work or not, by bb project; `unsent` the client time still in bb. `zoho` is why
  * Zoho could not be read when it could not: never taken for nothing outstanding there.
  */
final case class Outstanding(
  today: String,
  noClient: Vector[(String, Unsent)],
  unsent: Vector[(ZohoPlace, Unsent)],
  zoho: Either[String, ZohoOpen]):
  import Outstanding.*

  /** Every client with something outstanding, by name, each with its projects. */
  def clients: Vector[Client] =
    val places = unsent.map(_._1) ++ zoho.fold(_ => Vector.empty, _.places)
    places.groupBy(_.customerId).toVector.map { (_, own) =>
      Client(
        own.head.customerName,
        own.distinctBy(_.project).sortBy(_.project).map(p =>
          Project(
            p.project,
            unsent.collect { case (at, u) if at.customerId == p.customerId && at.project == p.project => u }.foldLeft(Unsent.none)(_ + _),
            zoho.map(_.at(p))
          )
        ).filterNot(_.isEmpty)
      )
    }.filter(_.projects.nonEmpty).sortBy(c => (c.name.toLowerCase, c.name))

  def noClientTotal: Unsent = noClient.map(_._2).foldLeft(Unsent.none)(_ + _)
  def unsentTotal: Unsent   = unsent.map(_._2).foldLeft(Unsent.none)(_ + _)

  def encode: Wire.Obj =
    Wire.obj(
      "today"    -> Wire.Str(today),
      "noClient" -> Wire.Arr(noClient.map((name, u) => Wire.obj("name" -> Wire.Str(name), "unsent" -> encodeUnsent(u)))),
      "unsent"   -> Wire.Arr(unsent.map((p, u) => Wire.obj("place" -> encodePlace(p), "unsent" -> encodeUnsent(u)))),
      zoho match
        case Left(error) => "zohoError" -> Wire.Str(error)
        case Right(open) =>
          "zoho" -> Wire.obj(
            "entries"  -> Wire.Arr(open.entries.map(e =>
              Wire.obj("place" -> encodePlace(e.place), "day" -> Wire.Str(e.day), "minutes" -> Wire.Num(e.minutes.toDouble))
            )),
            "invoices" -> Wire.Arr(open.invoices.map(i =>
              Wire.obj(
                "place"        -> encodePlace(i.place),
                "number"       -> Wire.Str(i.number),
                "day"          -> Wire.Str(i.day),
                "dueDay"       -> Wire.Str(i.dueDay),
                "balanceCents" -> Wire.Num(i.balanceCents.toDouble),
                "draft"        -> Wire.Bool(i.draft)
              )
            ))
          )
    )

object Outstanding:
  /** A client's Zoho project, or with an empty name what the client is invoiced outside any. */
  final case class Project(name: String, unsent: Unsent, zoho: Either[String, ZohoOpen]):
    def isEmpty: Boolean = unsent.isEmpty && zoho.forall(z => z.entries.isEmpty && z.invoices.isEmpty)

  final case class Client(name: String, projects: Vector[Project])

  private def encodePlace(p: ZohoPlace): Wire =
    Wire.obj("customerId" -> Wire.Str(p.customerId), "customerName" -> Wire.Str(p.customerName), "project" -> Wire.Str(p.project))

  private def encodeUnsent(u: Unsent): Wire =
    Wire.obj(
      "readyMs"  -> Wire.Num(u.readyMs.toDouble),
      "toDecide" -> Wire.Obj(u.toDecide.toVector.map((k, ms) => k.text -> Wire.Num(ms.toDouble)).sortBy(_._1)),
      "readySince" -> Wire.opt(u.readySince.map(s => Wire.obj("at" -> Wire.Num(s.at.toDouble), "day" -> Wire.Str(s.day))))
    )

  /** None when any part cannot be read: a part left out would read as nothing outstanding. */
  def decode(value: Wire): Option[Outstanding] =
    def str(v: Wire, name: String)                                 = v.field(name).flatMap(_.asStr)
    def num(v: Wire, name: String)                                 = v.field(name).flatMap(_.asNum).map(_.toLong)
    def all[A](items: Vector[Option[A]]): Option[Vector[A]]        = Option.when(items.forall(_.isDefined))(items.flatten)
    def each[A](v: Wire, name: String)(read: Wire => Option[A])    = v.field(name).flatMap(_.asArr).flatMap(items => all(items.map(read)))
    def place(v: Wire)                                             =
      for id <- str(v, "customerId"); name <- str(v, "customerName"); project <- str(v, "project")
      yield ZohoPlace(id, name, project)
    def unsent(v: Wire)                                            =
      for
        ready <- num(v, "readyMs")
        keys  <- v.field("toDecide").flatMap(_.asObj).flatMap(ks => all(ks.map((k, ms) => BlockKey.parse(k).zip(ms.asNum.map(_.toLong)))))
        since <- v.field("readySince").fold(Some(None))(s => num(s, "at").zip(str(s, "day")).map((at, day) => Some(Moment(at, day))))
      yield Unsent(ready, keys.toMap, since)
    def entry(v: Wire)                                             =
      for p <- v.field("place").flatMap(place); day <- str(v, "day"); minutes <- num(v, "minutes")
      yield UninvoicedEntry(p, day, minutes)
    def invoice(v: Wire)                                           =
      for
        p       <- v.field("place").flatMap(place); number <- str(v, "number"); day <- str(v, "day"); due <- str(v, "dueDay")
        balance <- num(v, "balanceCents"); draft           <- v.field("draft").flatMap(_.asBool)
      yield OpenInvoice(p, number, day, due, balance, draft)
    for
      today    <- str(value, "today")
      noClient <- each(value, "noClient")(v => str(v, "name").zip(v.field("unsent").flatMap(unsent)))
      own      <- each(value, "unsent")(v => v.field("place").flatMap(place).zip(v.field("unsent").flatMap(unsent)))
      zoho     <- str(value, "zohoError").map(Left(_)).orElse(value.field("zoho").flatMap(z =>
                    each(z, "entries")(entry).zip(each(z, "invoices")(invoice)).map((es, is) => Right(ZohoOpen(es, is)))
                  ))
    yield Outstanding(today, noClient, own, zoho)
