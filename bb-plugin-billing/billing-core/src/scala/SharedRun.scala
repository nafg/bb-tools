package billingcore

/** Back-to-back shared stretches of the same threads, divided alike: shown and decided as one. */
final case class SharedRun private (blocks: Vector[SharedBlock]):
  def start: Long               = blocks.head.start
  def end: Long                 = blocks.last.end
  def durationMs: Long          = blocks.map(_.durationMs).sum
  def threadIds: Vector[String] = blocks.head.threadIds.toVector.sorted
  def billable: Set[String]     = blocks.head.billable

  private def summed(of: SharedBlock => Map[String, Long]): Map[String, Long] =
    blocks.flatMap(of).groupMapReduce(_._1)(_._2)(_ + _)

  /** What each thread has of it, what of that was sent, and what is decided to be nobody's. */
  val shares: Map[String, Long]  = summed(_.shares)
  val sentFor: Map[String, Long] = summed(_.sentFor)
  def nobodyMs: Long             = blocks.map(_.nobodyMs).sum
  def undecidedMs: Long          = blocks.map(_.undecidedMs).sum

  /** How much of it is still anyone's to give. */
  def unsentMs: Long = blocks.map(_.unsentMs).sum

  def toDecide: Boolean = blocks.exists(_.toDecide)

  /** How all of it was divided; none while any of it is undecided. */
  def decision: Option[Allocation] = Option.when(undecidedMs == 0)(Allocation.of(shares, nobodyMs))

  /** Whether the thread has all of it that was not sent. */
  def hasRest(threadId: String): Boolean =
    unsentMs > 0 && shares.getOrElse(threadId, 0L) - sentFor.getOrElse(threadId, 0L) == unsentMs

  /** Whether any of it was decided that was not sent, and so can be taken back. */
  def canReopen: Boolean = undecidedMs < unsentMs

  def covers(at: Long): Boolean = start <= at && at < end

  /** The decisions, one for each stretch, that divide it as `next` says (none: open again), each made on the stretch as
    * this run has it.
    */
  def decide(next: Option[Allocation]): Vector[Decision] =
    val seen = blocks.map(b => b.key -> b.seen).toMap
    val made = next match
      case Some(split: Allocation.Portions) =>
        Allocation.spread(split, blocks.map(b => b.key -> b.durationMs)).map((key, a) => Decision(key, Some(a)))
      case _                                => blocks.map(b => Decision(b.key, next))
    made.map(d => d.copy(seen = seen.get(d.key)))

object SharedRun:
  /** `blocks`, run together where they follow one another. */
  def of(blocks: Seq[SharedBlock]): Vector[SharedRun] =
    blocks.sortBy(_.start).foldLeft(Vector.empty[SharedRun]) { (runs, b) =>
      runs.lastOption match
        case Some(run)
            if run.end == b.start && run.blocks.last.threadIds == b.threadIds &&
              run.blocks.last.decision == b.decision && run.sentFor.keySet == b.sentFor.keySet =>
          runs.init :+ SharedRun(run.blocks :+ b)
        case _ => runs :+ SharedRun(Vector(b))
    }
