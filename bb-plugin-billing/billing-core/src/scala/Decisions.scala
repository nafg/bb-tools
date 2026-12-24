package billingcore

/** How the reviewer divided one shared stretch. */
enum Allocation:
  /** The whole stretch goes to one of its threads. */
  case WholeTo(threadId: String)

  /** Each listed thread gets this many milliseconds, and nobody the rest, which is said and never left to be noticed.
    * [[Allocation.split]] makes one that accounts for a whole stretch.
    */
  case Portions(ms: Map[String, Long], nobodyMs: Long)

  /** None of the stretch is billed. */
  case Nobody

  /** What each thread gets of the time not sent yet, in a stretch of `lengthMs` of which `sentFor` was sent already.
    * What was sent stands, whatever is decided. None when the decision hands out more than that leaves.
    */
  def ofUnsent(lengthMs: Long, sentFor: Map[String, Long]): Option[Map[String, Long]] =
    val left = lengthMs - sentFor.values.sum
    this match
      case WholeTo(t)      => Some(Map(t -> left).filter(_._2 > 0))
      case Nobody          => Some(Map.empty)
      case Portions(ms, _) =>
        val more = ms.map((t, v) => t -> (v - sentFor.getOrElse(t, 0L))).filter(_._2 > 0)
        Option.when(more.values.sum <= left)(more)

  /** The wire and storage form: `{"kind":"wholeTo","threadId":…}`, `{"kind":"portions","ms":{…},"nobodyMs":…}`,
    * `{"kind":"nobody"}`.
    */
  def encode: Wire.Obj =
    this match
      case WholeTo(threadId)      => Wire.obj("kind" -> Wire.Str("wholeTo"), "threadId" -> Wire.Str(threadId))
      case Portions(ms, nobodyMs) =>
        Wire.obj(
          "kind"     -> Wire.Str("portions"),
          "ms"       -> Wire.Obj(ms.toVector.map((t, v) => t -> Wire.Num(v.toDouble))),
          "nobodyMs" -> Wire.Num(nobodyMs.toDouble)
        )
      case Nobody                 => Wire.obj("kind" -> Wire.Str("nobody"))

object Allocation:
  /** The division of a stretch of `lengthMs` that gives each of `amounts` its milliseconds and `rest` all that is left
    * (none: nobody), so that it always accounts for the whole stretch.
    */
  def split(lengthMs: Long, amounts: Map[String, Long], rest: Option[String]): Either[String, Allocation] =
    val left = lengthMs - amounts.values.sum
    if amounts.values.exists(_ < 0) then Left("portions cannot be negative")
    else if left < 0 then Left(s"that is ${Durations.toTheSecond(-left)} more than the stretch holds")
    else
      val ms = rest.fold(amounts)(t => amounts.updated(t, amounts.getOrElse(t, 0L) + left)).filter(_._2 > 0)
      Right(of(ms, if rest.isEmpty then left else 0L))

  /** The simplest allocation that says this. */
  def of(ms: Map[String, Long], nobodyMs: Long): Allocation =
    val gets = ms.filter(_._2 > 0)
    if gets.isEmpty then Nobody
    else if gets.size == 1 && nobodyMs == 0 then WholeTo(gets.head._1)
    else Portions(gets, nobodyMs)

  /** A division of back-to-back pieces of a stretch, each `(its key, its length)`, as one division per piece: each
    * thread's milliseconds fill the pieces in order, threads in order of id, then nobody's.
    */
  def spread[K](allocation: Portions, pieces: Seq[(K, Long)]): Vector[(K, Allocation)] =
    val left = scala.collection.mutable.Map.from(allocation.ms)
    pieces.toVector.map { (key, length) =>
      var room   = length
      val shares = allocation.ms.keys.toVector.sorted.map { t =>
        val take = math.min(left(t), room)
        left(t) -= take
        room -= take
        t -> take
      }
      key -> of(shares.toMap, room)
    }

  def decode(value: Wire): Option[Allocation] =
    value.field("kind").flatMap(_.asStr) match
      case Some("wholeTo")  => value.field("threadId").flatMap(_.asStr).filter(_.nonEmpty).map(WholeTo.apply)
      case Some("portions") =>
        for
          entries <- value.field("ms").flatMap(_.asObj)
          ms       = entries.map((t, v) => t -> v.asNum.map(_.toLong))
          if ms.forall(_._2.nonEmpty)
          nobody  <- value.field("nobodyMs").flatMap(_.asNum)
        yield Portions(ms.map((t, v) => t -> v.get).toMap, nobody.toLong)
      case Some("nobody")   => Some(Nobody)
      case _                => None

  /** Rejects an allocation that names threads outside the stretch, or that does not account for exactly all of it. */
  def validate(allocation: Allocation, block: OverlapBlock): Either[String, Allocation] =
    allocation match
      case WholeTo(threadId) if !block.threadIds(threadId) => Left(s"thread $threadId is not part of this overlap")
      case Portions(ms, nobodyMs)                          =>
        val strangers = ms.keySet -- block.threadIds
        val said      = ms.values.sum + nobodyMs
        if strangers.nonEmpty then Left(s"threads not part of this overlap: ${strangers.toSeq.sorted.mkString(", ")}")
        else if nobodyMs < 0 || ms.values.exists(_ < 0) then Left("portions cannot be negative")
        else if said != block.durationMs then
          Left(
            s"the split accounts for ${Durations.toTheSecond(said)} of a stretch of ${Durations.toTheSecond(block.durationMs)}: " +
              "say who gets the rest, or that nobody does"
          )
        else Right(of(ms, nobodyMs))
      case other                                           => Right(other)

/** What the user says of a shared stretch: how its time is to be divided, or (none) that this is open again. `seen` is
  * how the stretch was divided on the screen the user decided it on: when it is divided otherwise by now, the decision
  * is refused, so that one made on a screen that is out of date never undoes a later one. None: decide it whatever it
  * is now.
  */
final case class Decision(key: BlockKey, allocation: Option[Allocation], seen: Option[SeenDivision] = None)

/** How a shared stretch was divided at some moment: what each thread had of it, and what was nobody's. */
final case class SeenDivision private (shares: Map[String, Long], nobodyMs: Long):
  def encode: Wire.Obj =
    Wire.obj(
      "shares"   -> Wire.Obj(shares.toVector.sorted.map((t, v) => t -> Wire.Num(v.toDouble))),
      "nobodyMs" -> Wire.Num(nobodyMs.toDouble)
    )

object SeenDivision:
  /** A thread with none of it is the same as one not named. */
  def apply(shares: Map[String, Long], nobodyMs: Long): SeenDivision = new SeenDivision(shares.filter(_._2 != 0), nobodyMs)

  def decode(value: Wire): Option[SeenDivision] =
    for
      shares   <- value.field("shares").flatMap(_.asObj)
      amounts   = shares.flatMap((t, v) => v.asNum.map(t -> _.toLong))
      if amounts.size == shares.size
      nobodyMs <- value.field("nobodyMs").flatMap(_.asNum)
    yield SeenDivision(amounts.toMap, nobodyMs.toLong)

/** A shared stretch as the user decides it: which of its threads bill, and who has its time. `shares` is what each
  * thread has of it, of which `sentFor` was sent to Zoho and so is no longer decided; `nobodyMs` is decided to be
  * nobody's, and the rest is undecided.
  */
final case class SharedBlock(
  block: OverlapBlock,
  billable: Set[String],
  shares: Map[String, Long],
  nobodyMs: Long,
  sentFor: Map[String, Long]):
  export block.{durationMs, end, key, start, threadIds}

  def undecidedMs: Long = durationMs - shares.values.sum - nobodyMs

  /** How it is divided now, for a decision to say it was made on. */
  def seen: SeenDivision = SeenDivision(shares, nobodyMs)

  /** How much of it is still anyone's to give. */
  def unsentMs: Long = durationMs - sentFor.values.sum

  /** How all of it was divided; none while any of it is undecided. */
  def decision: Option[Allocation] = Option.when(undecidedMs == 0)(Allocation.of(shares, nobodyMs))

  /** True when it waits on a decision; one with no client thread in it never does. */
  def toDecide: Boolean = undecidedMs > 0 && billable.nonEmpty

  /** It as `next` would leave it (none: undecided). What was sent stands. */
  def decided(next: Option[Allocation]): SharedBlock =
    next.flatMap(_.ofUnsent(durationMs, sentFor)) match
      case None       => copy(shares = sentFor, nobodyMs = 0)
      case Some(more) =>
        copy(
          shares = (sentFor.keySet ++ more.keySet).map(t => t -> (sentFor.getOrElse(t, 0L) + more.getOrElse(t, 0L))).toMap,
          nobodyMs = unsentMs - more.values.sum
        )

  def encode: Wire.Obj =
    def ms(of: Map[String, Long]) = Wire.Obj(of.toVector.sorted.map((t, v) => t -> Wire.Num(v.toDouble)))
    Wire.obj(
      "key"      -> Wire.Str(key.text),
      "billable" -> Wire.strings(billable.toVector.sorted),
      "shares"   -> ms(shares),
      "nobodyMs" -> Wire.Num(nobodyMs.toDouble),
      "sentFor"  -> ms(sentFor)
    )

object SharedBlock:
  def decode(value: Wire): Option[SharedBlock] =
    def ms(name: String) = value.field(name).flatMap(_.asObj).map(_.map((t, v) => t -> v.asNum.map(_.toLong)))
      .filter(_.forall(_._2.nonEmpty)).map(_.map((t, v) => t -> v.get).toMap)
    for
      key      <- value.field("key").flatMap(_.asStr).flatMap(BlockKey.parse)
      billable <- value.field("billable").flatMap(_.asArr).map(_.flatMap(_.asStr).toSet)
      shares   <- ms("shares")
      nobodyMs <- value.field("nobodyMs").flatMap(_.asNum)
      sentFor  <- ms("sentFor")
      if nobodyMs >= 0 && shares.values.sum + nobodyMs <= key.end - key.start
    yield SharedBlock(OverlapBlock(key.day, key.start, key.end, key.threadIds), billable, shares, nobodyMs.toLong, sentFor)

final case class ZohoTarget(
  projectId: String,
  projectName: String,
  taskId: String,
  taskName: String,
  customerId: String,
  customerName: String):
  def encode: Wire.Obj =
    Wire.obj(
      "projectId"    -> Wire.Str(projectId),
      "projectName"  -> Wire.Str(projectName),
      "taskId"       -> Wire.Str(taskId),
      "taskName"     -> Wire.Str(taskName),
      "customerId"   -> Wire.Str(customerId),
      "customerName" -> Wire.Str(customerName)
    )

object ZohoTarget:
  def decode(value: Wire): Option[ZohoTarget] =
    def str(name: String) = value.field(name).flatMap(_.asStr)
    for
      projectId <- str("projectId"); projectName <- str("projectName"); taskId      <- str("taskId")
      taskName  <- str("taskName"); customerId   <- str("customerId"); customerName <- str("customerName")
    yield ZohoTarget(projectId, projectName, taskId, taskName, customerId, customerName)
