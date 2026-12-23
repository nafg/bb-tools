package billingcore

/** Who has an instant of recorded time. There is one answer for every instant, so no time can be billed for two
  * threads, or be anyone's without a screen that says whose.
  */
enum Holder:
  /** Sent to Zoho for the thread: a fact, whatever is decided or recorded later. */
  case Sent(threadId: String)

  /** The thread's, and not sent: it was attended alone, or a decision gave the time to it. */
  case Unsent(threadId: String)

  /** Decided to be billed for no thread. */
  case Nobody

  /** Shared, and not decided. */
  case Undecided

/** A part of a stretch of recorded time that one holder has. */
final case class Held(start: Long, end: Long, holder: Holder):
  def durationMs: Long = end - start

/** A stretch in which the same threads were attended throughout, with who has each part of it: `parts` follow one
  * another from its start to its end.
  */
final case class HeldStretch private[billingcore] (block: OverlapBlock, parts: Vector[Held])

/** Who has every instant of the recording. What was sent is settled first, since it stands; then what was decided
  * holds; and what nobody has decided is [[Holder.Undecided]], never dropped.
  */
final class Ownership private (val stretches: Vector[HeldStretch]):
  private val byThreadDay: Map[(String, String), Vector[HeldStretch]] =
    stretches.flatMap(s => s.block.threadIds.toVector.map(t => (t, s.block.day) -> s)).groupMap(_._1)(_._2)

  /** Who has each part of the time `threadId` was recorded in from `start` to `end` of `day`, in order. */
  def of(threadId: String, day: String, start: Long, end: Long): Vector[Held] =
    byThreadDay.getOrElse((threadId, day), Vector.empty).iterator
      .filter(s => s.block.start < end && s.block.end > start)
      .flatMap(_.parts)
      .filter(p => p.start < end && p.end > start)
      .map(p => p.copy(start = math.max(p.start, start), end = math.min(p.end, end)))
      .toVector

object Ownership:
  /** `recording` is every thread's, whole days, deleted threads' too: a shared stretch is known by all the threads in
    * it. `sent` is the time submissions billed. `divisions` are the latest first, and the latest said about an instant
    * holds, however the recording is cut now. Each instant is looked up on its own, so what is said or sent of one
    * changes no other.
    */
  def of(recording: Seq[DayInterval], sent: Seq[Span], divisions: Seq[Division]): Ownership =
    val sentInOrder  = sent.toVector.sortBy(_.start)
    val dividedByDay = divisions.groupBy(_.key.day)
    Ownership(recording.groupBy(_.day).toVector.sortBy(_._1).flatMap { (day, own) =>
      val divided = dividedByDay.getOrElse(day, Vector.empty)
      val from    = own.map(_.start).min
      val to      = own.map(_.end).max
      val billed  = keptByFirst(sentInOrder.filter(s => s.start < to && s.end > from)).map(s => Held(s.start, s.end, Holder.Sent(s.threadId)))
      Overlaps.attended(day, own).map { block =>
        val sentHere = clip(billed, block.start, block.end)
        val free     = Ranges.minus((block.start, block.end), sentHere.map(b => (b.start, b.end)))
        val unsent   =
          if block.threadIds.size == 1 then free.map((s, e) => Held(s, e, Holder.Unsent(block.threadIds.head)))
          else
            val (open, held) = divided.filter(d => d.key.start < block.end && d.key.end > block.start)
              .foldLeft((free, Vector.empty[Held])) { case ((open, held), d) =>
                val said = open.flatMap((s, e) => d.of(s, e, block.threadIds))
                (open.flatMap(Ranges.minus(_, said.map(h => (h.start, h.end)))), held ++ said)
              }
            held ++ open.map((s, e) => Held(s, e, Holder.Undecided))
        HeldStretch(block, (sentHere ++ unsent).sortBy(_.start))
      }
    })

  /** `sent`, in order, each moment once: where two threads were sent for the same time in the past, the first keeps it
    * here; both stay sent.
    */
  private[billingcore] def keptByFirst(sent: Vector[Span]): Vector[Span] =
    sent.foldLeft(Vector.empty[Span]) { (acc, s) =>
      val start = math.max(s.start, acc.lastOption.fold(s.start)(_.end))
      if s.end > start then acc :+ s.copy(start = start) else acc
    }

  private def clip(parts: Vector[Held], start: Long, end: Long): Vector[Held] =
    parts.filter(p => p.start < end && p.end > start).map(p => p.copy(start = math.max(p.start, start), end = math.min(p.end, end)))
