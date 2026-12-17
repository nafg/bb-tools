package activitycore

/** The gap rule: signals on one thread no further apart than `gapMs` form one
  * interval, and the time between two signals further apart than that counts
  * as nothing.
  */
/** When an agent's turn counts as the user's own time: they waited on it rather than turning to something else. A turn
  * up to `capMs` long is not worth switching away from; a longer one is, so none of it counts. Turns starting before
  * `since` never count, so time recorded before the rule took effect reads as it did.
  */
final case class WaitRule(capMs: Long, since: Long)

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
    * `rule.since`, no longer than `rule.capMs`, after which the user came back to the thread, with an attention signal
    * on it reaching into the `gapMs` after the turn ended.
    */
  def waited(turns: Iterable[AgentSpan], attention: Iterable[Signal], gapMs: Long, rule: WaitRule): Vector[Signal] =
    val byThread = attention.groupBy(_.threadId)
    turns.toVector.filter { t =>
      t.start >= rule.since && t.end - t.start <= rule.capMs &&
      byThread.getOrElse(t.threadId, Nil).exists(g => g.start <= t.end + gapMs && g.end >= t.end)
    }.map(t => Signal(s"waited-${t.threadId}-${t.start}", t.threadId, SignalKind.Turn, t.start, t.end, "waited"))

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
