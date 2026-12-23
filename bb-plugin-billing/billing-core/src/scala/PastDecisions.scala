package billingcore

/** Decisions kept from before a [[Division]] named the moments each thread got: only how much each was to have. */
object PastDecisions:
  /** The moments of `decision`, given that `sent` was sent since or before, and `recorded` in the stretch it is about.
    *
    * While what was sent fits the amounts, the threads get the rest of theirs one after the other, which is how the
    * stretch was divided until now. Once it does not, because a thread was sent for its share and also for time it
    * turned out to have been there alone, that time counts as its own, and the others get theirs of what is left.
    */
  def divided(decision: Decision, recorded: Seq[Interval], sent: Seq[Span]): Division =
    val key                                        = decision.key
    def within(start: Long, end: Long)             = Option.when(start < key.end && end > key.start)((math.max(start, key.start), math.min(end, key.end)))
    def lengthOf(parts: Iterable[Division.Part])   = parts.collect { case Division.Part(s, e, Some(t)) => t -> (e - s) }.groupMapReduce(_._1)(_._2)(_ + _)
    def without(from: (Long, Long), parts: Vector[Division.Part]) = Ranges.minus(from, parts.map(p => (p.start, p.end)))
    val gone = Ownership.keptByFirst(sent.toVector.sortBy(_.start)).flatMap(s => within(s.start, s.end).map(Division.Part(_, _, Some(s.threadId))))
    val parts = decision.allocation.fold(Vector.empty[Division.Part]) { allocation =>
      (allocation, allocation.ofUnsent(key.end - key.start, lengthOf(gone))) match
        case (Allocation.WholeTo(t), _)               => Vector(Division.Part(key.start, key.end, Some(t)))
        case (Allocation.Nobody, _)                   => Vector(Division.Part(key.start, key.end, None))
        case (_: Allocation.Portions, Some(amounts))  => gone ++ Division.handOut(without((key.start, key.end), gone), amounts)
        case (Allocation.Portions(ms, _), None)       =>
          val (alone, shared) = Overlaps.attended(key.day, recorded.flatMap(i => within(i.start, i.end).map(DayInterval(key.day, i.threadId, _, _))))
            .filter(_.threadIds.subsetOf(key.threadIds)).partition(_.threadIds.size == 1)
          val own             = gone ++ alone.flatMap(b => without((b.start, b.end), gone).map(Division.Part(_, _, b.threadIds.headOption)))
          val had             = lengthOf(own)
          own ++ Division.handOut(shared.flatMap(b => without((b.start, b.end), gone)), ms.map((t, v) => t -> (v - had.getOrElse(t, 0L))))
    }
    Division(key, parts.sortBy(_.start))

  /** How they were kept: an allocation, or `{"kind":"undecided"}` for a stretch opened again. */
  def decode(key: BlockKey, value: Wire): Option[Decision] =
    if value.field("kind").contains(Wire.Str("undecided")) then Some(Decision(key, None))
    // At first a split did not say what nobody gets.
    else Allocation.decode(value).orElse(value.asObj.flatMap(fields => Allocation.decode(Wire.Obj(fields :+ ("nobodyMs" -> Wire.Num(0))))))
      .map(a => Decision(key, Some(a)))
