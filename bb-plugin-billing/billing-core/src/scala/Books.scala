package billingcore

import activitycore.Window

/** Everything recorded, and where every part of it stands: the one answer that each screen, each price and each send is
  * a view of. It is worked out from its [[Books.Sources]] alone, whole, so two views cannot disagree and none can be
  * out of date with another.
  */
final class Books private (val sources: Books.Sources):
  import sources.*

  val ownership: Ownership = Ownership.of(recording, covering.filter(_.billed).map(_.span), divisions)

  /** Every stretch of the threads that still exist. */
  val stretches: Vector[LedgerStretch] =
    Ledger.of(
      recording.filterNot(i => deleted(i.threadId)).map(i => Window(i.threadId, i.day, i.start, i.end)).flatMap(w =>
        if Windows.mayBeCut(w) then
          Windows.subdivide(
            w,
            messageTimes.getOrElse(w.threadId, throw IllegalStateException(s"the messages of thread ${w.threadId} were not read"))
          )
        else Vector(w)
      ),
      ownership,
      covering,
      struck,
      traces
    )

  private val byThread = stretches.groupBy(_.window.threadId)

  def stretchesOf(threadId: String): Vector[LedgerStretch] = byThread.getOrElse(threadId, Vector.empty)

  /** Every shared stretch with time in it that was not sent. */
  val shared: Vector[SharedBlock] =
    ownership.stretches.filter(_.block.threadIds.size >= 2).map(s => sharedBlock(s.block, s.parts)).filter(_.unsentMs > 0)

  private def sharedBlock(block: OverlapBlock, parts: Vector[Held]): SharedBlock =
    def of(pick: PartialFunction[Holder, String]) =
      parts.flatMap(p => pick.lift(p.holder).map(_ -> p.durationMs)).groupMapReduce(_._1)(_._2)(_ + _)
    SharedBlock(
      block,
      block.threadIds.filter(bills),
      shares = of { case Holder.Sent(t) => t; case Holder.Unsent(t) => t },
      nobodyMs = parts.filter(_.holder == Holder.Nobody).map(_.durationMs).sum,
      sentFor = of { case Holder.Sent(t) => t }
    )

  /** Who has the time `key` names, where the threads it names, and no others, were attended all through it. A stretch
    * still growing is found by how it was, too.
    */
  private def heldAt(key: BlockKey): Option[Vector[Held]] =
    ownership.stretches.find(s =>
      s.block.day == key.day && s.block.threadIds == key.threadIds && s.block.start <= key.start && key.end <= s.block.end
    ).map(
      _.parts.filter(p => p.start < key.end && p.end > key.start)
        .map(p => p.copy(start = math.max(p.start, key.start), end = math.min(p.end, key.end)))
    )

  /** The decision as it is to be kept, or why it may not be made. What was sent stands, so it can only be about what
    * that leaves.
    */
  def divide(decision: Decision): Either[String, Division] =
    val key  = decision.key
    val span = OverlapBlock(key.day, key.start, key.end, key.threadIds)
    for
      parts <- heldAt(key).filter(ps => sharedBlock(span, ps).unsentMs > 0)
                 .toRight("that time is not shared as it was, or all of it was sent; look at it again")
      _     <- Either.cond(
                 decision.seen.forall(_ == sharedBlock(span, parts).seen),
                 (),
                 "that stretch was decided differently since you looked at it; look at it again"
               )
      made  <- decision.allocation.fold(Right(Division(key, Vector.empty)): Either[String, Division]) { asked =>
                 val sent = parts.collect { case Held(s, e, Holder.Sent(t)) => Division.Part(s, e, Some(t)) }
                 for
                   valid   <- Allocation.validate(asked, span)
                   amounts <- valid.ofUnsent(span.durationMs, sharedBlock(span, parts).sentFor)
                                .toRight("that gives away more than what was already sent of the stretch leaves")
                 yield
                   val free = Ranges.minus((key.start, key.end), sent.map(p => (p.start, p.end)))
                   Division(key, (sent ++ Division.handOut(free, amounts)).sortBy(_.start))
               }
    yield made

  private val sharedByDay = shared.groupBy(_.block.day)

  /** The shared stretches with a thread and a moment in common with any of `of`. */
  def sharedWith(of: Seq[LedgerStretch]): Vector[SharedBlock] =
    of.groupBy(_.window.day).toVector.sortBy(_._1).flatMap { (day, own) =>
      sharedByDay.getOrElse(day, Vector.empty)
        .filter(b => own.exists(l => b.threadIds(l.window.threadId) && l.window.start < b.end && l.window.end > b.start))
    }

  /** Whether all of `spans` is time that can be billed now: each its thread's own, not sent, settled or left out, and
    * none of it named twice.
    */
  def mayBill(spans: Vector[Span]): Boolean =
    spans.groupMap(_.threadId)(s => (s.start, s.end)).forall { (thread, asked) =>
      val open = stretchesOf(thread).filter(_.state.draftable).flatMap(_.own).map(o => (o.start, o.end))
      Ranges.lengthOf(Ranges.union(asked)) == Ranges.lengthOf(asked) && asked.forall(Ranges.minus(_, open).isEmpty)
    }

  /** What a submission of `draft` would bill. */
  def plan(draft: Vector[LedgerStretch]): SubmissionPlan =
    val (undecided, decided) = sharedWith(draft).partition(_.undecidedMs > 0)
    SubmissionPlan(draft.sortBy(l => (l.window.start, l.window.threadId)), undecided.filter(_.toDecide), decided)

object Books:
  /** All that the books are worked out from. */
  final case class Sources(
    /** Every thread's, cut at local midnight: deleted threads' too. */
    recording: Vector[DayInterval],
    deleted: Set[String],
    /** When the user wrote to each thread with a window long enough to be cut there (see [[Windows.mayBeCut]]). */
    messageTimes: Map[String, Vector[Long]],
    covering: Vector[CoveredBy],
    struck: Coverage,
    /** The latest first. */
    divisions: Vector[Division],
    traces: Map[String, Vector[ZohoTrace]],
    /** The threads that are client work. */
    bills: Set[String])

  def of(sources: Sources): Books = Books(sources)
