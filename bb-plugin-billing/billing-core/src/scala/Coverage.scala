package billingcore

/** A span of one thread's recording. */
final case class Span(threadId: String, start: Long, end: Long):
  def durationMs: Long = end - start

  /** The stable text form, the same as [[activitycore.Window.key]] gives a stretch: `thread|start|end`. */
  def key: String = s"$threadId|$start|$end"

object Span:
  def parse(key: String): Option[Span] =
    key.split('|') match
      case Array(thread, start, end) if thread.nonEmpty =>
        for s <- start.toLongOption; e <- end.toLongOption yield Span(thread, s, e)
      case _                                            => None

/** What is covered, per thread, by the submissions that exist. Billed is a property of each stretch of recording: it
  * lies inside a submission's spans or it does not. There is no "billed until"; "up to here" is only a way to pick
  * stretches for a submission.
  */
final case class Coverage(spans: Map[String, Vector[Span]]):
  /** The parts of `[start, end)` of `threadId` that no submission covers, in order. */
  def uncovered(threadId: String, start: Long, end: Long): Vector[(Long, Long)] =
    Ranges.minus((start, end), spans.getOrElse(threadId, Vector.empty).map(s => (s.start, s.end)))

  /** True when the whole of `[start, end)` of `threadId` lies inside the spans. */
  def coversAll(threadId: String, start: Long, end: Long): Boolean = uncovered(threadId, start, end).isEmpty

/** Arithmetic on ranges of time, each `[start, end)`. */
object Ranges:
  /** What `cuts` leave of `range`, in order. */
  def minus(range: (Long, Long), cuts: Iterable[(Long, Long)]): Vector[(Long, Long)] =
    cuts.foldLeft(Vector(range)) { (open, cut) =>
      open.flatMap((s, e) =>
        if cut._2 <= s || cut._1 >= e then Vector((s, e))
        else Vector((s, math.min(e, cut._1)), (math.max(s, cut._2), e)).filter((a, b) => b > a)
      )
    }

  /** The ranges in order, those that touch or overlap joined. */
  def union(ranges: Iterable[(Long, Long)]): Vector[(Long, Long)] =
    ranges.toVector.sorted.foldLeft(Vector.empty[(Long, Long)]) { (acc, r) =>
      acc.lastOption match
        case Some((a, b)) if r._1 <= b => acc.init :+ (a, math.max(b, r._2))
        case _                         => acc :+ r
    }

  def lengthOf(ranges: Iterable[(Long, Long)]): Long = ranges.iterator.map((s, e) => e - s).sum

object Coverage:
  val empty: Coverage = Coverage(Map.empty)

  def of(spans: Seq[Span]): Coverage = Coverage(spans.groupBy(_.threadId).view.mapValues(_.toVector).toMap)
