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

/** Who has every instant of the recording. What was sent is settled first, since it stands; decisions divide only what
  * that leaves; and what nobody has decided is [[Holder.Undecided]], never dropped.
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
    * it. `sent` is the time submissions billed. `decisions` are the latest first, and the latest said about an instant
    * holds, however the recording is cut now: a decision is about the time it was made on. It says nothing of an
    * instant where a thread it did not know of was there too, or one it gives time to was not.
    */
  def of(recording: Seq[DayInterval], sent: Seq[Span], decisions: Seq[Decision]): Ownership =
    val sentInOrder  = sent.toVector.sortBy(_.start)
    val decidedByDay = decisions.groupBy(_.key.day)
    Ownership(recording.groupBy(_.day).toVector.sortBy(_._1).flatMap { (day, own) =>
      val decided = decidedByDay.getOrElse(day, Vector.empty).toVector
      val from    = (own.map(_.start) ++ decided.map(_.key.start)).min
      val to      = (own.map(_.end) ++ decided.map(_.key.end)).max
      // Where two threads were sent for the same time in the past, the first keeps it here; both stay sent.
      val billed  = sentInOrder.filter(s => s.start < to && s.end > from).foldLeft(Vector.empty[Held]) { (acc, s) =>
        val start = math.max(s.start, acc.lastOption.fold(s.start)(_.end))
        if s.end > start then acc :+ Held(start, s.end, Holder.Sent(s.threadId)) else acc
      }
      val said    = decided.map(d => d -> divide(d, clip(billed, d.key.start, d.key.end)))
      Overlaps.attended(day, own).map { block =>
        val sentHere = clip(billed, block.start, block.end)
        val free     = Ranges.minus((block.start, block.end), sentHere.map(b => (b.start, b.end)))
        val unsent   =
          if block.threadIds.size == 1 then free.map((s, e) => Held(s, e, Holder.Unsent(block.threadIds.head)))
          else
            val (open, held) = said.filter((d, _) => d.key.start < block.end && d.key.end > block.start && d.appliesTo(block.threadIds))
              .foldLeft((free, Vector.empty[Held])) { case ((open, held), (d, parts)) =>
                (open.flatMap(Ranges.minus(_, Seq((d.key.start, d.key.end)))), held ++ open.flatMap((s, e) => clip(parts, s, e)))
              }
            held ++ open.map((s, e) => Held(s, e, Holder.Undecided))
        HeldStretch(block, (sentHere ++ unsent).sortBy(_.start))
      }
    })

  private def clip(parts: Vector[Held], start: Long, end: Long): Vector[Held] =
    parts.filter(p => p.start < end && p.end > start).map(p => p.copy(start = math.max(p.start, start), end = math.min(p.end, end)))

  /** Who the decision gives what `billed` leaves of its stretch: each thread its time in order of id, then nobody. */
  private def divide(d: Decision, billed: Vector[Held]): Vector[Held] =
    val free    = Ranges.minus((d.key.start, d.key.end), billed.map(b => (b.start, b.end)))
    val sentFor = billed.collect { case b @ Held(_, _, Holder.Sent(t)) => t -> b.durationMs }.groupMapReduce(_._1)(_._2)(_ + _)
    d.allocation.flatMap(_.ofUnsent(d.key.end - d.key.start, sentFor)) match
      case None          => free.map((s, e) => Held(s, e, Holder.Undecided))
      case Some(amounts) =>
        free.foldLeft((Vector.empty[Held], amounts.toVector.sortBy(_._1))) { case ((done, owed), (start, end)) =>
          @scala.annotation.tailrec
          def go(at: Long, owed: Vector[(String, Long)], done: Vector[Held]): (Vector[Held], Vector[(String, Long)]) =
            if at >= end then (done, owed)
            else
              owed match
                case (t, ms) +: rest =>
                  val to = math.min(end, at + ms)
                  go(to, if to - at < ms then (t, ms - (to - at)) +: rest else rest, done :+ Held(at, to, Holder.Unsent(t)))
                case _               => (done :+ Held(at, end, Holder.Nobody), owed)
          go(start, owed, done)
        }._1
