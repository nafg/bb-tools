package billingcore

/** One Zoho entry as the user confirmed it: exactly the time it bills, all of `day`, and what goes to Zoho for it. */
final case class EntryToSend(spans: Vector[Span], day: String, billedMinutes: Long, notes: String):
  def exactMs: Long = spans.map(_.durationMs).sum

/** A send as the user confirmed it. It names the time itself, so nothing recorded or decided since can get into it; time
  * in it that can no longer be billed stops it.
  */
final case class Confirmed(
  target: ZohoTarget,
  /** The ids of the entries made in Zoho outside this plugin that the user was shown beside it. */
  seenInZoho: Set[String],
  entries: Vector[EntryToSend]):
  def encode: Wire.Obj =
    Wire.obj(
      "target"     -> target.encode,
      "seenInZoho" -> Wire.strings(seenInZoho.toVector.sorted),
      "entries"    -> Wire.Arr(entries.map(e =>
        Wire.obj(
          "spans"         -> Wire.strings(e.spans.map(_.key)),
          "day"           -> Wire.Str(e.day),
          "billedMinutes" -> Wire.Num(e.billedMinutes.toDouble),
          "notes"         -> Wire.Str(e.notes)
        )
      ))
    )

object Confirmed:
  def decode(value: Wire): Option[Confirmed] =
    def all[A](values: Vector[Wire])(read: Wire => Option[A]): Option[Vector[A]] =
      Some(values.map(read)).filter(_.forall(_.nonEmpty)).map(_.flatten)
    def entry(e: Wire): Option[EntryToSend] =
      for
        spans   <- e.field("spans").flatMap(_.asArr).flatMap(all(_)(_.asStr.flatMap(Span.parse)))
        day     <- e.field("day").flatMap(_.asStr)
        minutes <- e.field("billedMinutes").flatMap(_.asNum)
        notes   <- e.field("notes").flatMap(_.asStr)
      yield EntryToSend(spans, day, minutes.toLong, notes)
    for
      target  <- value.field("target").flatMap(ZohoTarget.decode)
      seen    <- value.field("seenInZoho").flatMap(_.asArr).flatMap(all(_)(_.asStr))
      entries <- value.field("entries").flatMap(_.asArr).flatMap(all(_)(entry))
    yield Confirmed(target, seen.toSet, entries)
