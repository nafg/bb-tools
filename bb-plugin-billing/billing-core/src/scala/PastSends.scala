package billingcore

/** Submissions made before a submission's spans were exactly the time it billed. Their spans were whole stretches, with
  * time in them that had been decided for other threads; that time was not billed, and would stay hidden from those
  * threads for good.
  */
object PastSends:
  /** A submission to Zoho whose `spans` are whole stretches. `billed` is what it billed on each day: the minutes, and
    * the recorded time they were rounded from where that was kept.
    */
  final case class Past(sentAt: Long, spans: Vector[Span], billed: Map[String, Billed])
  final case class Billed(minutes: Long, exactMs: Option[Long]):
    /** Whether `ms` of time holds all that was billed. */
    def isWithin(ms: Long): Boolean =
      exactMs.fold(ZohoEntries.roundedUp(ms, 1) >= minutes)(exact => ms + RoundingMs >= exact)

  /** Shares of a split were once rounded down to the millisecond, each on its own. */
  private val RoundingMs = 100L

  /** The spans of one day of a past submission without the time decided for others when it was sent. Where that would
    * leave less than was billed, `spans` are as they were and `certain` is false: some of that time was billed after
    * all, and must not be billed again.
    */
  final case class Corrected(day: String, spans: Vector[Span], certain: Boolean)

  /** `decisions` come with when each was last made. Only one made before the send can have kept time out of it. The
    * recording may have been cut otherwise since, so several may have been made on the same time; it stays with the
    * submission when any of them, even one made again since, gives it to the thread that was sent.
    */
  def corrected(past: Past, decisions: Seq[(Decision, Long)], calendar: Calendar): Vector[Corrected] =
    val byDay = decisions.toVector.groupBy(_._1.key.day)
    Intervals.splitByDay(past.spans.map(s => Interval(s.threadId, s.start, s.end)), calendar)
      .groupBy(_.day).toVector.sortBy(_._1).map { (day, whole) =>
        val kept = whole.flatMap { i =>
          val said          = byDay.getOrElse(day, Vector.empty).filter((d, _) =>
            d.key.threadIds(i.threadId) && d.key.start < i.end && d.key.end > i.start
          ).flatMap { (d, at) =>
            Ownership.of(d.key.threadIds.toSeq.map(DayInterval(day, _, d.key.start, d.key.end)), sent = Nil, Seq(d))
              .of(i.threadId, day, i.start, i.end).map(_ -> at)
          }
          val (own, others) = said.partition(_._1.holder == Holder.Unsent(i.threadId))
          val notItsOwn     = others.collect { case (h, at) if at < past.sentAt => (h.start, h.end) }
            .flatMap(Ranges.minus(_, own.map((o, _) => (o.start, o.end))))
          Ranges.minus((i.start, i.end), notItsOwn).map((s, e) => Span(i.threadId, s, e))
        }
        if past.billed.getOrElse(day, Billed(0, None)).isWithin(kept.map(_.durationMs).sum) then Corrected(day, kept, certain = true)
        else Corrected(day, whole.map(i => Span(i.threadId, i.start, i.end)), certain = false)
      }
