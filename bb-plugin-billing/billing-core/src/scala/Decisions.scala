package billingcore

/** How the reviewer divided one overlap block. */
enum Allocation:
  /** The whole block goes to one of its threads. */
  case WholeTo(threadId: String)

  /** Each listed thread gets this many milliseconds; the rest of the block is billed to nobody. */
  case Portions(ms: Map[String, Long])

  /** None of the block is billed. */
  case Nobody

  /** What each thread receives from a block of `blockMs`. */
  def share(blockMs: Long): Map[String, Long] =
    this match
      case WholeTo(threadId) => Map(threadId -> blockMs)
      case Portions(ms)      => ms
      case Nobody            => Map.empty

  /** The wire and storage form: `{"kind":"wholeTo","threadId":…}`, `{"kind":"portions","ms":{…}}`, `{"kind":"nobody"}`.
    */
  def encode: Wire.Obj =
    this match
      case WholeTo(threadId) => Wire.obj("kind" -> Wire.Str("wholeTo"), "threadId" -> Wire.Str(threadId))
      case Portions(ms)      =>
        Wire.obj("kind" -> Wire.Str("portions"), "ms" -> Wire.Obj(ms.toVector.map((t, v) => t -> Wire.Num(v.toDouble))))
      case Nobody            => Wire.obj("kind" -> Wire.Str("nobody"))

object Allocation:
  /** One allocation for back-to-back pieces of a stretch, each `(its length, its allocation)`: all to one thread or
    * to nobody when every piece says so, else each thread's shares added up.
    */
  def join(pieces: Seq[(Long, Allocation)]): Allocation =
    pieces.map(_._2).distinct match
      case Seq(only @ (WholeTo(_) | Nobody)) => only
      case _                                 =>
        Portions(pieces.flatMap((ms, a) => a.share(ms)).groupMapReduce(_._1)(_._2)(_ + _).filter(_._2 > 0))

  /** A split of back-to-back pieces of a stretch, each `(its key, its length)`, as one decision per piece: each
    * thread's milliseconds fill the pieces in order, threads in order of id, so no piece is given more than it holds.
    * Whatever the split leaves of a piece is billed to nobody.
    */
  def spread[K](ms: Map[String, Long], pieces: Seq[(K, Long)]): Vector[(K, Allocation)] =
    val left = scala.collection.mutable.Map.from(ms)
    pieces.toVector.map { (key, length) =>
      var room  = length
      val shares = ms.keys.toVector.sorted.flatMap { t =>
        val take = math.min(left(t), room)
        left(t) -= take
        room -= take
        Option.when(take > 0)(t -> take)
      }
      key -> Portions(shares.toMap)
    }

  def decode(value: Wire): Option[Allocation] =
    value.field("kind").flatMap(_.asStr) match
      case Some("wholeTo")  => value.field("threadId").flatMap(_.asStr).filter(_.nonEmpty).map(WholeTo.apply)
      case Some("portions") =>
        value.field("ms").flatMap(_.asObj).flatMap { entries =>
          val ms = entries.map((t, v) => t -> v.asNum.map(_.toLong))
          Option.when(ms.forall(_._2.nonEmpty))(Portions(ms.map((t, v) => t -> v.get).toMap))
        }
      case Some("nobody")   => Some(Nobody)
      case _                => None

  /** Rejects an allocation that names threads outside the block or hands out more than the block holds. */
  def validate(allocation: Allocation, block: OverlapBlock): Either[String, Allocation] =
    allocation match
      case WholeTo(threadId) if !block.threadIds(threadId) => Left(s"thread $threadId is not part of this overlap")
      case Portions(ms)                                    =>
        val strangers = ms.keySet -- block.threadIds
        if strangers.nonEmpty then Left(s"threads not part of this overlap: ${strangers.toSeq.sorted.mkString(", ")}")
        else if ms.values.exists(_ < 0) then Left("portions cannot be negative")
        else if ms.values.sum > block.durationMs then Left("portions add up to more than the overlap holds")
        else Right(Portions(ms.filter(_._2 > 0)))
      case other                                           => Right(other)

final case class Decision(key: BlockKey, allocation: Allocation)

/** A shared stretch as the user decides it: which of its threads bill, its decision, if it has one, and the threads
  * whose time in it was already sent to Zoho (see [[Decisions.refusing]]).
  */
final case class SharedBlock(
  block: OverlapBlock,
  billable: Set[String],
  decision: Option[Allocation],
  sentFor: Set[String] = Set.empty):
  export block.{durationMs, end, key, start, threadIds}

  /** True when it waits on a decision; one with no client thread in it never does. */
  def toDecide: Boolean = decision.isEmpty && billable.nonEmpty

  /** Whether its decision may become `next` (none: undecided) now, given what was sent. */
  def allows(next: Option[Allocation]): Boolean = Decisions.refusing(key, decision, next, sentFor).isEmpty

  def encode: Wire.Obj =
    Wire.obj(
      "key"      -> Wire.Str(key.text),
      "billable" -> Wire.strings(billable.toVector.sorted),
      "decision" -> Wire.opt(decision.map(_.encode)),
      "sentFor"  -> Wire.strings(sentFor.toVector.sorted)
    )

object SharedBlock:
  def decode(value: Wire): Option[SharedBlock] =
    for
      key      <- value.field("key").flatMap(_.asStr).flatMap(BlockKey.parse)
      billable <- value.field("billable").flatMap(_.asArr).map(_.flatMap(_.asStr).toSet)
      decision <- value.field("decision").fold(Some(None))(d => Allocation.decode(d).map(Some(_)))
      sentFor  <- value.field("sentFor").flatMap(_.asArr).map(_.flatMap(_.asStr).toSet)
    yield SharedBlock(OverlapBlock(key.day, key.start, key.end, key.threadIds), billable, decision, sentFor)

object Decisions:
  /** The decision of each block: its own, else the joined decisions of pieces of it that cover it exactly, with the
    * same threads. Pieces come from stretches once cut where a ledger cut its own threads' long windows; a block now
    * spans them. A block only partly covered by pieces has no decision.
    */
  def resolve(blocks: Seq[OverlapBlock], stored: Map[BlockKey, Allocation]): Map[BlockKey, Allocation] =
    blocks.flatMap { b =>
      stored.get(b.key).orElse {
        val pieces = piecesOf(b.key, stored.keys).sortBy(_.start)
        val tiles  = pieces.nonEmpty && pieces.head.start == b.start && pieces.last.end == b.end &&
          pieces.zip(pieces.drop(1)).forall((x, y) => x.end == y.start)
        Option.when(tiles)(Allocation.join(pieces.map(k => (k.end - k.start) -> stored(k))))
      }.map(b.key -> _)
    }.toMap

  /** The decisions of `stored` that still apply: those of the shared stretches as `recording` (every thread's, whole
    * days) is cut now. One stored for a stretch that is now cut otherwise decides nothing.
    */
  def applying(recording: Seq[DayInterval], stored: Map[BlockKey, Allocation]): Map[BlockKey, Allocation] =
    val byDay = recording.groupBy(_.day)
    stored.groupBy(_._1.day).flatMap((day, own) => resolve(Overlaps.blocks(day, byDay.getOrElse(day, Nil)), own))

  /** The threads of the shared stretch `key` whose time in it was `sent` to Zoho, in part or whole. */
  def sentFor(key: BlockKey, sent: Coverage): Set[String] =
    key.threadIds.filter(t => sent.uncovered(t, key.start, key.end) != Vector((key.start, key.end)))

  /** The threads `sent` for (see [[sentFor]]) that stop the shared stretch `key`'s decision going from `now` to `next`
    * (each none when undecided), because the same minutes could then be billed to another thread too; none when it may
    * change. A stretch decided before its time was sent keeps that decision. One that was not may still go to the
    * threads it was sent for, or to nobody.
    */
  def refusing(key: BlockKey, now: Option[Allocation], next: Option[Allocation], sent: Set[String]): Set[String] =
    val goesOnlyToSent =
      now.isEmpty && next.forall(_.share(key.end - key.start).filter(_._2 > 0).keySet.subsetOf(sent))
    if now == next || goesOnlyToSent then Set.empty else sent

  /** The stored keys other than `key` that lie inside it, with its threads: what a decision on it replaces. */
  def piecesOf(key: BlockKey, stored: Iterable[BlockKey]): Vector[BlockKey] =
    stored.iterator.filter(k =>
      k != key && k.day == key.day && k.threadIds == key.threadIds && key.start <= k.start && k.end <= key.end
    ).toVector

/** A span of one thread's recording that a shared-stretch decision did not leave wholly to it: `shares` is what each
  * thread got of it, in milliseconds, its own included; the rest went to nobody.
  */
final case class GivenSpan(span: Span, shares: Map[String, Long]):
  def lengthMs: Long  = span.end - span.start
  def keptMs: Long    = shares.getOrElse(span.threadId, 0L)
  def to: Set[String] = shares.keySet - span.threadId

/** The time each thread gave up in decided shared stretches. */
final case class GivenAway(spans: Vector[GivenSpan]):
  private val wholly   = Coverage.of(spans.filter(_.keptMs == 0).map(_.span))
  private val byThread = spans.groupBy(_.span.threadId).view.mapValues(_.sortBy(_.span.start)).toMap

  /** The given spans in `[start, end)` of `threadId`, each with how much of it lies there; time in two counts once. */
  private def within(threadId: String, start: Long, end: Long): Vector[(GivenSpan, Long)] =
    byThread.getOrElse(threadId, Vector.empty).foldLeft((Vector.empty[(GivenSpan, Long)], start)) { case ((found, from), g) =>
      val counted = math.min(end, g.span.end) - math.max(from, g.span.start)
      if counted <= 0 then (found, from) else (found :+ (g -> counted), math.max(from, g.span.end))
    }._1

  /** True when the whole of `[start, end)` of `threadId` was given away. */
  def coversAll(threadId: String, start: Long, end: Long): Boolean = wholly.coversAll(threadId, start, end)

  /** Every thread that got some of `[start, end)` of `threadId`. */
  def recipients(threadId: String, start: Long, end: Long): Set[String] =
    within(threadId, start, end).flatMap(_._1.to).toSet

  /** How much of `[start, end)` `threadId` did not keep. */
  def givenMs(threadId: String, start: Long, end: Long): Long =
    within(threadId, start, end).map((g, counted) => counted - g.keptMs * counted / g.lengthMs).sum

  /** What each other thread got of `[start, end)` of `threadId`; less than [[givenMs]] when some went to nobody. */
  def gotMs(threadId: String, start: Long, end: Long): Map[String, Long] =
    within(threadId, start, end)
      .flatMap((g, counted) => g.to.toVector.map(t => t -> g.shares(t) * counted / g.lengthMs))
      .groupMapReduce(_._1)(_._2)(_ + _)

object GivenAway:
  val none: GivenAway = GivenAway(Vector.empty)

  def of(decisions: Map[BlockKey, Allocation]): GivenAway =
    GivenAway(decisions.toVector.flatMap { (k, a) =>
      val shares = a.share(k.end - k.start).filter(_._2 > 0)
      k.threadIds.toVector.map(t => GivenSpan(Span(t, k.start, k.end), shares)).filter(g => g.keptMs < g.lengthMs)
    })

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
