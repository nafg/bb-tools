package billingcore

/** A send or settle as the user confirmed it: where its time goes and the dated entries it makes. It is done only if
  * the plan worked out when it runs is the same.
  */
final case class Confirmed(target: Option[ZohoTarget], entries: Vector[Confirmed.Entry]):
  /** Whether `other` bills the same minutes on the same days to the same place, whatever its notes say. */
  def billsLike(other: Confirmed): Boolean =
    target == other.target && entries.map(e => e.day -> e.billedMinutes) == other.entries.map(e => e.day -> e.billedMinutes)

  def encode: Wire.Obj =
    Wire.obj(
      "target"  -> Wire.opt(target.map(_.encode)),
      "entries" -> Wire.Arr(entries.map(e =>
        Wire.obj("day" -> Wire.Str(e.day), "billedMinutes" -> Wire.Num(e.billedMinutes.toDouble), "notes" -> Wire.Str(e.notes))
      ))
    )

/** One of the Zoho entries a set of stretches is sent as: the stretches it covers, by key, and what was confirmed of it,
  * with the notes to send.
  */
final case class EntryToSend(stretches: Set[String], confirmed: Confirmed):
  def encode: Wire.Obj =
    Wire.obj("stretches" -> Wire.strings(stretches.toVector.sorted), "confirmed" -> confirmed.encode)

object EntryToSend:
  def decode(value: Wire): Option[EntryToSend] =
    for
      stretches <- value.field("stretches").flatMap(_.asArr).map(_.flatMap(_.asStr).toSet)
      confirmed <- value.field("confirmed").flatMap(Confirmed.decode)
    yield EntryToSend(stretches, confirmed)

object Confirmed:
  /** One dated entry: the minutes billed for the day, and its notes. */
  final case class Entry(day: String, billedMinutes: Long, notes: String)

  def decode(value: Wire): Option[Confirmed] =
    val target = value.field("target") match
      case None    => Some(None)
      case Some(t) => ZohoTarget.decode(t).map(Some(_))
    for
      t       <- target
      entries <- value.field("entries").flatMap(_.asArr)
      decoded  = entries.flatMap(e =>
                   for
                     day     <- e.field("day").flatMap(_.asStr)
                     minutes <- e.field("billedMinutes").flatMap(_.asNum)
                     notes   <- e.field("notes").flatMap(_.asStr)
                   yield Entry(day, minutes.toLong, notes)
                 )
      if decoded.length == entries.length
    yield Confirmed(t, decoded)
