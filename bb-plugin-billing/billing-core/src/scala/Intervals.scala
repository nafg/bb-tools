package billingcore

/** A span of attention on one thread, `[start, end)` in epoch milliseconds, as the activity recorder reports it. */
final case class Interval(threadId: String, start: Long, end: Long):
  def durationMs: Long = end - start

/** An interval clipped to one local day. */
final case class DayInterval(day: String, threadId: String, start: Long, end: Long):
  def durationMs: Long = end - start

object Intervals:
  /** `intervals` without the time already sent to Zoho for another thread: what was sent is that thread's, so no other
    * thread has it and there is nothing to decide about it. Where the interval's own thread was sent for that time too
    * (each its share of a split), it keeps it. Sorted by thread id, then start.
    */
  def withoutSentElsewhere(intervals: Seq[Interval], sent: Coverage): Vector[Interval] =
    def union(spans: Iterable[Span]): Vector[(Long, Long)] =
      spans.toVector.sortBy(_.start).foldLeft(Vector.empty[(Long, Long)]) { (acc, s) =>
        acc.lastOption match
          case Some((a, b)) if s.start <= b => acc.init :+ (a, math.max(b, s.end))
          case _                            => acc :+ (s.start, s.end)
      }
    def minus(range: (Long, Long), cuts: Iterable[(Long, Long)]): Vector[(Long, Long)] =
      cuts.foldLeft(Vector(range)) { (open, cut) =>
        open.flatMap((s, e) => Vector((s, math.min(e, cut._1)), (math.max(s, cut._2), e)).filter((a, b) => b > a))
      }
    def atMost(values: IndexedSeq[Long], limit: Long): Int =
      var lo = 0
      var hi = values.length
      while lo < hi do
        val mid = (lo + hi) >>> 1
        if values(mid) <= limit then lo = mid + 1 else hi = mid
      lo
    val all    = union(sent.spans.values.flatten)
    val starts = all.map(_._1)
    val own    = sent.spans.view.mapValues(union).toMap
    intervals.toVector.flatMap { i =>
      // The sent ranges reaching into the interval: they are disjoint and in order, so they start before its end and
      // begin no earlier than the last one starting at or before its start.
      val from    = math.max(0, atMost(starts, i.start) - 1)
      val reached = Iterator.range(from, all.length).map(all).takeWhile(_._1 < i.end).filter(_._2 > i.start).toVector
      val claimed = reached.flatMap(r => minus(r, own.getOrElse(i.threadId, Vector.empty)))
      minus((i.start, i.end), claimed).map((s, e) => Interval(i.threadId, s, e))
    }.sortBy(i => (i.threadId, i.start))

  /** Cuts every interval at local midnight so each piece lies within one day. Empty pieces are dropped. */
  def splitByDay(intervals: Seq[Interval], calendar: Calendar): Vector[DayInterval] =
    intervals.iterator.flatMap { interval =>
      Iterator
        .unfold(interval.start) { cursor =>
          if cursor >= interval.end then None
          else
            val next = calendar.nextDayStart(cursor)
            val end  = math.min(next, interval.end)
            Some(DayInterval(calendar.dayOf(cursor), interval.threadId, cursor, end) -> end)
        }
    }.filter(_.durationMs > 0).toVector
