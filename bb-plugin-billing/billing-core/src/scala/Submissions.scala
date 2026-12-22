package billingcore

import activitycore.Window

/** What a submission of `stretches` would bill, and what it must wait for. */
final case class SubmissionPlan(
  stretches: Vector[LedgerStretch],
  /** Shared stretches in it that involve a billable thread and still need a decision. */
  undecided: Vector[SharedBlock],
  /** Shared stretches in it that are decided, and not wholly sent. */
  decided: Vector[SharedBlock]):
  def windows: Vector[Window] = stretches.map(_.window)

  /** Exactly the time it bills. */
  def spans: Vector[Span] = stretches.flatMap(_.own)

  /** Billable milliseconds per local day. */
  val totalsByDay: Map[String, Long] =
    stretches.groupMapReduce(_.window.day)(_.ownMs)(_ + _).filter(_._2 > 0)

  def totalMs: Long = totalsByDay.values.sum

  /** It as one plan for each day it bills time on, in order: a Zoho entry has one date. */
  def byDay: Vector[(String, SubmissionPlan)] =
    totalsByDay.keys.toVector.sorted.map(day =>
      day -> SubmissionPlan(
        stretches.filter(_.window.day == day),
        undecided.filter(_.block.day == day),
        decided.filter(_.block.day == day)
      )
    )

object Submissions:
  /** The one-click decision for a plan: every undecided stretch with exactly one billable thread goes to it. */
  def soleBillableDecisions(undecided: Vector[SharedBlock]): Vector[Decision] =
    undecided.collect { case b if b.billable.size == 1 => Decision(b.key, Some(Allocation.WholeTo(b.billable.head))) }

object Windows:
  /** The shortest piece a cut may leave at the end of a window. */
  val MinTailMs: Long = 15 * 60_000L

  /** How long a window may run before it is cut at a message. */
  val MaxMs: Long = 60 * 60_000L

  /** Whether [[subdivide]] may cut `window`, so that the message times matter. */
  def mayBeCut(window: Window): Boolean = window.durationMs >= MaxMs + MinTailMs

  /** Cuts a window longer than `maxMs` into pieces at the user's own message times, so each piece reads as one stretch
    * of work: a cut goes at the first message after the piece reaches `maxMs`, unless it would leave a tail shorter
    * than `MinTailMs`. A window with no messages to cut at stays whole. Keys stay stable because message times do not
    * change.
    */
  def subdivide(window: Window, messageTimes: Seq[Long], maxMs: Long = MaxMs): Vector[Window] =
    val cuts   = messageTimes.filter(t => t > window.start && t < window.end).sorted
    val starts = cuts.foldLeft(Vector(window.start)) { (acc, t) =>
      if t - acc.last >= maxMs && window.end - t >= MinTailMs then acc :+ t else acc
    }
    starts.zip(starts.drop(1) :+ window.end).map((s, e) => window.copy(start = s, end = e))
