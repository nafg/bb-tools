package billingcore

/** Shared stretches that lie close together, shown and decided as one timeline: how they group, how the timeline is
  * cut into rows, and how tall a row is drawn.
  */
object OverlapArea:
  /** Shared stretches no further apart than this are one area. */
  val GapMs: Long = 5 * 60_000L

  /** The items, in time order, grouped into areas: each item joins the area before it when it starts no more than
    * [[GapMs]] after that area ends.
    */
  def group[A](items: Seq[A])(start: A => Long, end: A => Long): Vector[Vector[A]] =
    items.sortBy(start).foldLeft(Vector.empty[(Long, Vector[A])]) { (areas, a) =>
      areas.lastOption match
        case Some((areaEnd, members)) if start(a) - areaEnd <= GapMs =>
          areas.init :+ (math.max(areaEnd, end(a)) -> (members :+ a))
        case _ => areas :+ (end(a) -> Vector(a))
    }.map(_._2)

  /** `[start, end)` cut at every cut inside it, in order; no piece is empty. */
  def rows(start: Long, end: Long, cuts: Iterable[Long]): Vector[(Long, Long)] =
    val bounds = (cuts.iterator.filter(c => c > start && c < end) ++ Iterator(start, end)).toVector.distinct.sorted
    bounds.zip(bounds.drop(1))

  /** The height of a row of `ms`: it grows with the log of the length, so a row of seconds and one of minutes are both
    * readable on one screen.
    */
  def heightPx(ms: Long): Double =
    math.min(MaxPx, MinPx + 7 * math.log(1 + ms / 1000.0) / math.log(2))

  private val MinPx = 16.0
  private val MaxPx = 84.0
