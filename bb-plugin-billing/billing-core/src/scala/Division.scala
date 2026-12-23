package billingcore

/** A decision as it is kept: whom each moment of a shared stretch was given to. The moments are chosen once, when it is
  * made, so nothing sent, undone or recorded later can move one thread's time to another. Moments in none of its
  * `parts` are open.
  */
final case class Division(key: BlockKey, parts: Vector[Division.Part]):
  /** Who has the time from `start` to `end`, in which `threads` were attended, by what was decided. It says nothing (is
    * empty) where a thread it did not know of was there, and it leaves open what it gives to a thread that was not.
    */
  def of(start: Long, end: Long, threads: Set[String]): Vector[Held] =
    val (from, to) = (math.max(start, key.start), math.min(end, key.end))
    if from >= to || !threads.subsetOf(key.threadIds) then Vector.empty
    else
      val here = parts.filter(p => p.start < to && p.end > from).map { p =>
        val holder = p.to match
          case None                  => Holder.Nobody
          case Some(t) if threads(t) => Holder.Unsent(t)
          case Some(_)               => Holder.Undecided
        Held(math.max(p.start, from), math.min(p.end, to), holder)
      }
      (here ++ Ranges.minus((from, to), here.map(h => (h.start, h.end))).map((s, e) => Held(s, e, Holder.Undecided))).sortBy(_.start)

  def encode: Wire.Arr =
    Wire.Arr(parts.map(p =>
      Wire.obj("start" -> Wire.Num(p.start.toDouble), "end" -> Wire.Num(p.end.toDouble), "to" -> Wire.opt(p.to.map(Wire.Str(_))))
    ))

object Division:
  /** Time given to one thread, or to nobody. */
  final case class Part(start: Long, end: Long, to: Option[String])

  /** `free`, in order, handed out: each thread's `amounts` in order of id, then nobody's. */
  def handOut(free: Vector[(Long, Long)], amounts: Map[String, Long]): Vector[Part] =
    free.foldLeft((Vector.empty[Part], amounts.toVector.filter(_._2 > 0).sortBy(_._1))) { case ((done, owed), (start, end)) =>
      @scala.annotation.tailrec
      def go(at: Long, owed: Vector[(String, Long)], done: Vector[Part]): (Vector[Part], Vector[(String, Long)]) =
        if at >= end then (done, owed)
        else
          owed match
            case (t, ms) +: rest =>
              val to = math.min(end, at + ms)
              go(to, if to - at < ms then (t, ms - (to - at)) +: rest else rest, done :+ Part(at, to, Some(t)))
            case _               => (done :+ Part(at, end, None), owed)
      go(start, owed, done)
    }._1

  def decode(key: BlockKey, value: Wire): Option[Division] =
    value.asArr.map(_.map(v =>
      for
        start <- v.field("start").flatMap(_.asNum)
        end   <- v.field("end").flatMap(_.asNum)
        to    <- v.field("to").fold(Some(None))(_.asStr.map(Some(_)))
      yield Part(start.toLong, end.toLong, to)
    )).filter(_.forall(_.nonEmpty)).map(parts => Division(key, parts.flatten))
