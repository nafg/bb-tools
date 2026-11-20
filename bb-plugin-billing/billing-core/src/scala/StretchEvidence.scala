package billingcore

import activitycore.{Signal, SignalKind}

/** What the recorder saw of the threads of a shared stretch: the signals of the user's own attention that put each
  * thread in it.
  */
object StretchEvidence:
  /** The attention signals of `threadIds` that reach into `[start, end)`, and each thread's last one ending by `start`
    * and first one starting at or after `end`: the two ends of a gap that was bridged across the stretch. In time
    * order.
    */
  def around(signals: Seq[Signal], threadIds: Set[String], start: Long, end: Long): Vector[Signal] =
    val ofThreads = signals.filter(g => threadIds(g.threadId) && SignalKind.Attention(g.kind))
    val inside    = ofThreads.filter(reachesInto(_, start, end))
    val edges     = ofThreads.groupBy(_.threadId).values.flatMap { gs =>
      gs.filter(_.end <= start).maxByOption(_.end) ++ gs.filter(_.start >= end).minByOption(_.start)
    }
    (inside ++ edges).distinct.sortBy(g => (g.start, g.end)).toVector

  /** Whether `g` reaches into `[start, end)`: a point signal lies in it, a span overlaps it. */
  def reachesInto(g: Signal, start: Long, end: Long): Boolean =
    if g.start == g.end then start <= g.start && g.start < end else g.start < end && g.end > start
