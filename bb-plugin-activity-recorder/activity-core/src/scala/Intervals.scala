package activitycore

/** How the user's attention is read beyond the gap rule, for time from `since` on; time before it reads as it did
  * before these rules.
  *
  *   - An agent turn the user waited on is their time: one up to `waitCapMs` long is not worth switching away from; a
  *     longer one is, so none of it counts.
  *   - While the user speaks to a thread, that time is that thread's alone: no other thread has it.
  */
final case class AttentionRules(waitCapMs: Long, since: Long)

/** The gap rule: signals on one thread no further apart than `gapMs` form one
  * interval, and the time between two signals further apart than that counts
  * as nothing.
  */
object Intervals:
  /** Merges `signals` per thread and clips the result to `[from, to)`. Pass
    * every signal that could join one inside the window, which is those
    * reaching into `[from - gapMs, to + gapMs]`. A point signal inside the
    * window stays as a zero-length interval; one on the window's edge or
    * beyond is dropped. Sorted by thread id, then start.
    */
  def derive(signals: Iterable[Signal], gapMs: Long, from: Long, to: Long): Vector[Interval] =
    signals
      .groupBy(_.threadId)
      .toVector
      .sortBy((threadId, _) => threadId)
      .flatMap { (threadId, ofThread) =>
        merge(threadId, ofThread.toVector.sortBy(signal => (signal.start, signal.end)), gapMs)
          .flatMap(clip(_, from, to))
      }

  /** The agent turns the user waited on, as signals of kind `Turn` to derive intervals with: those starting at or after
    * `rules.since`, no longer than `rules.waitCapMs`, after which the user came back to the thread, with an attention
    * signal on it reaching into the `gapMs` after the turn ended.
    */
  def waited(turns: Iterable[AgentSpan], attention: Iterable[Signal], gapMs: Long, rules: AttentionRules): Vector[Signal] =
    // Per thread, the signals by start with the latest end so far: a turn ending at `end` was come back to when some
    // signal starting by `end + gapMs` ends at or after `end`.
    val byThread = attention.groupBy(_.threadId).view.mapValues { gs =>
      val sorted = gs.toVector.sortBy(_.start)
      (sorted.map(_.start), sorted.map(_.end).scanLeft(Long.MinValue)(math.max).tail)
    }.toMap
    def cameBack(threadId: String, end: Long): Boolean =
      byThread.get(threadId).exists { (starts, latestEnds) =>
        val upTo = countAtMost(starts, end + gapMs)
        upTo > 0 && latestEnds(upTo - 1) >= end
      }
    turns.toVector.filter { t =>
      t.start >= rules.since && t.end - t.start <= rules.waitCapMs && cameBack(t.threadId, t.end)
    }.map(t => Signal(s"waited-${t.threadId}-${t.start}", t.threadId, SignalKind.Turn, t.start, t.end, "waited"))

  /** `intervals` with the time the user spent speaking to another thread taken out of each, from `since` on: while
    * they speak to one thread, no other thread has that time. Where they spoke to the interval's own thread too, it
    * keeps the time. A zero-length interval stays as it is. Sorted by thread id, then start.
    */
  def claimed(intervals: Iterable[Interval], speech: Iterable[Signal], since: Long): Vector[Interval] =
    val spans   = speech.iterator.filter(_.kind == SignalKind.Speech).flatMap { s =>
      val start = math.max(s.start, since)
      Option.when(start < s.end)((s.threadId, start, s.end))
    }.toVector.sortBy(_._2)
    val starts  = spans.map(_._2)
    val longest = spans.map((_, s, e) => e - s).maxOption.getOrElse(0L)
    // The spans reaching into `[from, to)`: none starting before `from - longest` can.
    def reachingInto(from: Long, to: Long) =
      spans.slice(countAtMost(starts, from - longest - 1), countAtMost(starts, to - 1)).filter((_, _, e) => e > from)
    intervals.toVector.flatMap { i =>
      if i.start == i.end then Vector(i)
      else
        val within  = reachingInto(i.start, i.end)
        val own     = union(within.collect { case (t, s, e) if t == i.threadId => (s, e) })
        val others  = union(within.collect { case (t, s, e) if t != i.threadId => (s, e) })
        val removed = others.flatMap(r => minus(r, own))
        minus((i.start, i.end), removed).map((s, e) => i.copy(start = s, end = e))
    }.sortBy(i => (i.threadId, i.start))

  /** How many of the ascending `values` are at most `limit`. */
  private def countAtMost(values: IndexedSeq[Long], limit: Long): Int =
    var lo = 0
    var hi = values.length
    while lo < hi do
      val mid = (lo + hi) >>> 1
      if values(mid) <= limit then lo = mid + 1 else hi = mid
    lo

  /** The ranges merged where they overlap or touch, in order. */
  private def union(ranges: Vector[(Long, Long)]): Vector[(Long, Long)] =
    ranges.sorted.foldLeft(Vector.empty[(Long, Long)]) { (acc, r) =>
      acc.lastOption match
        case Some((s, e)) if r._1 <= e => acc.init :+ (s, math.max(e, r._2))
        case _                         => acc :+ r
    }

  /** What is left of `range` after taking out the ordered, disjoint `cuts`. */
  private def minus(range: (Long, Long), cuts: Vector[(Long, Long)]): Vector[(Long, Long)] =
    val (rest, cursor) = cuts.foldLeft((Vector.empty[(Long, Long)], range._1)) { case ((acc, from), (s, e)) =>
      if e <= from || s >= range._2 then (acc, from)
      else (if s > from then acc :+ (from, s) else acc, math.max(from, e))
    }
    if cursor < range._2 then rest :+ (cursor, range._2) else rest

  private def merge(threadId: String, sortedByStart: Vector[Signal], gapMs: Long): Vector[Interval] =
    sortedByStart.foldLeft(Vector.empty[Interval]) { (merged, signal) =>
      merged.lastOption match
        case Some(last) if signal.start - last.end <= gapMs =>
          merged.init :+ last.copy(end = math.max(last.end, signal.end), kinds = last.kinds + signal.kind)
        case _ => merged :+ Interval(threadId, signal.start, signal.end, Set(signal.kind))
    }

  private def clip(interval: Interval, from: Long, to: Long): Option[Interval] =
    val start = math.max(interval.start, from)
    val end   = math.min(interval.end, to)
    if start < end then Some(interval.copy(start = start, end = end))
    else if interval.start == interval.end && from <= interval.start && interval.start < to then Some(interval)
    else None
