package billingcore

import activitycore.Window

/** Stretches of one day that could go to Zoho as one time entry, with their billable time and what the entry would say. */
final case class ProposedEntry(windows: Vector[Window], exactMs: Long, notes: String):
  def day: String = windows.head.day

  private def isSliver: Boolean = exactMs < ProposedEntry.LeastMs

  /** The time between the two, zero when they touch or overlap. */
  private def gapTo(other: ProposedEntry): Long =
    (for a <- windows; b <- other.windows yield math.max(0L, math.max(a.start, b.start) - math.min(a.end, b.end))).min

  /** Both as one entry. Its notes say what each was, except of one with no time, which nobody is billed for. */
  private def joined(sliver: ProposedEntry): ProposedEntry =
    ProposedEntry(
      windows ++ sliver.windows,
      exactMs + sliver.exactMs,
      ZohoEntries.joinLines(Vector(this, sliver).filter(_.exactMs > 0).map(_.notes).distinct)
    )

object ProposedEntry:
  /** Less time than this can come to no minutes in Zoho once its day is rounded. */
  val LeastMs: Long = 60_000

  /** The entries with each one under [[LeastMs]] joined to the nearest in time of its day, one that is long enough if
    * there is any. One stays apart when it is alone on its day, or when no other has room in its notes for what it was.
    */
  @scala.annotation.tailrec
  def joinSlivers(entries: Vector[ProposedEntry]): Vector[ProposedEntry] =
    val joins =
      for
        (sliver, from) <- entries.zipWithIndex if sliver.isSliver
        (host, into)   <- entries.zipWithIndex if into != from && host.day == sliver.day
        whole           = host.joined(sliver) if whole.notes.length <= ZohoEntries.NotesMaxLength
      yield (from, into, whole, (host.isSliver, host.gapTo(sliver)))
    joins.minByOption(_._4) match
      case None                         => entries
      case Some((from, into, whole, _)) => joinSlivers(entries.updated(into, whole).patch(from, Nil, 1))
