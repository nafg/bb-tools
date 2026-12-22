package billingcore

import activitycore.Window

/** The one state a stretch of a thread's recording is in. A stretch is billed when a submission covers it, and not
  * otherwise; the other cases say why an uncovered stretch is, or is not, offered for a draft.
  */
enum StretchState:
  /** Nothing covers it; it can go into a draft. */
  case Unbilled

  /** The user struck it out: it stays unbilled and out of drafts until put back. */
  case LeftOut

  /** The agent put this time into Zoho by hand in the thread; out of drafts unless the user includes it anyway. */
  case InZohoByHand(trace: ZohoTrace)

  /** Covered by a submission that sent it to Zoho. */
  case Sent(submissionId: String)

  /** Covered by a submission that settled it without billing. */
  case Settled(submissionId: String)

  /** Nothing covers it, but all of it lies in shared stretches decided against its thread: `to` got the time (empty
    * when nobody did), so none of it is this thread's to bill.
    */
  case GivenAway(to: Set[String])

  /** True when a draft may include this stretch. */
  def draftable: Boolean =
    this match
      case Unbilled | InZohoByHand(_)                    => true
      case LeftOut | Sent(_) | Settled(_) | GivenAway(_) => false

  /** True when "everything unbilled" takes it without being asked. */
  def unbilledByDefault: Boolean = this == Unbilled

  def encode: Wire.Obj =
    import Wire.Str
    this match
      case Unbilled            => Wire.obj("kind" -> Str("unbilled"))
      case LeftOut             => Wire.obj("kind" -> Str("leftOut"))
      case InZohoByHand(trace) => Wire.obj("kind" -> Str("inZohoByHand"), "trace" -> trace.encode)
      case Sent(id)            => Wire.obj("kind" -> Str("sent"), "submissionId" -> Str(id))
      case Settled(id)         => Wire.obj("kind" -> Str("settled"), "submissionId" -> Str(id))
      case GivenAway(to)       => Wire.obj("kind" -> Str("givenAway"), "to" -> Wire.strings(to.toVector.sorted))

object StretchState:
  def decode(value: Wire): Option[StretchState] =
    def submission = value.field("submissionId").flatMap(_.asStr)
    value.field("kind").flatMap(_.asStr) match
      case Some("unbilled")     => Some(Unbilled)
      case Some("leftOut")      => Some(LeftOut)
      case Some("inZohoByHand") => value.field("trace").flatMap(ZohoTrace.decode).map(InZohoByHand.apply)
      case Some("sent")         => submission.map(Sent.apply)
      case Some("settled")      => submission.map(Settled.apply)
      case Some("givenAway")    => value.field("to").flatMap(_.asArr).map(to => GivenAway(to.flatMap(_.asStr).toSet))
      case _                    => None

/** A span of a thread's recording that one submission covers. */
final case class CoveredBy(submissionId: String, billed: Boolean, span: Span)

/** One stretch of the ledger: a piece of the recording and its state. `givenMs` is how much of it shared-stretch
  * decisions gave to other threads or to nobody.
  */
final case class LedgerStretch(window: Window, state: StretchState, givenMs: Long = 0):
  def key: String = window.key

  /** The time of it that is its own thread's to bill. */
  def keptMs: Long = window.durationMs - givenMs

object Ledger:
  /** The ledger's stretches for the given stretches of recording: each is cut where a submission's coverage or a
    * strike-out begins or ends, so every piece has exactly one state whatever the windows were cut into. A piece is
    * not cut where time given away begins or ends: it is given away only when all of it is. `traces` is the Zoho timer
    * evidence per thread.
    */
  def of(
    windows: Seq[Window],
    covering: Seq[CoveredBy],
    struck: Coverage,
    givenAway: GivenAway,
    traces: Map[String, Seq[ZohoTrace]]): Vector[LedgerStretch] =
    val coveringOf = covering.groupBy(_.span.threadId)
    windows.toVector.flatMap { w =>
      val spans = coveringOf.getOrElse(w.threadId, Nil).filter(c => c.span.start < w.end && c.span.end > w.start)
      val struckEdges = struck.spans.getOrElse(w.threadId, Vector.empty).flatMap(s => Vector(s.start, s.end))
      val cuts        = (Vector(w.start, w.end) ++ spans.flatMap(c => Vector(c.span.start, c.span.end)) ++ struckEdges)
        .filter(t => t >= w.start && t <= w.end).distinct.sorted
      cuts.zip(cuts.drop(1)).map { (s, e) =>
        val piece = w.copy(start = s, end = e)
        val state = spans.find(c => c.span.start <= s && c.span.end >= e) match
          case Some(c) if c.billed => StretchState.Sent(c.submissionId)
          case Some(c)             => StretchState.Settled(c.submissionId)
          case None                =>
            if struck.coversAll(w.threadId, s, e) then StretchState.LeftOut
            else if givenAway.coversAll(w.threadId, s, e) then StretchState.GivenAway(givenAway.recipients(w.threadId, s, e))
            else
              traces.getOrElse(w.threadId, Nil).find(_.touches(s, e)) match
                case Some(t) => StretchState.InZohoByHand(t)
                case None    => StretchState.Unbilled
        LedgerStretch(piece, state, givenAway.givenMs(w.threadId, s, e))
      }
    }.sortBy(l => (l.window.start, l.window.threadId))

  /** The recording by state, each stretch without what it gave away. In-Zoho-by-hand stretches are unbilled too, and counted apart. */
  def totals(stretches: Seq[LedgerStretch]): Totals =
    stretches.foldLeft(Totals.zero) { (before, l) =>
      val t  = before.copy(givenAwayMs = before.givenAwayMs + l.givenMs)
      val ms = l.keptMs
      def from = Some(t.firstUnbilledAt.fold(l.window.start)(math.min(_, l.window.start)))
      l.state match
        case StretchState.Unbilled        => t.copy(unbilledMs = t.unbilledMs + ms, firstUnbilledAt = from)
        case StretchState.InZohoByHand(_) =>
          t.copy(unbilledMs = t.unbilledMs + ms, inZohoByHandMs = t.inZohoByHandMs + ms, firstUnbilledAt = from)
        case StretchState.LeftOut         => t.copy(leftOutMs = t.leftOutMs + ms)
        case StretchState.Sent(_)         => t.copy(sentMs = t.sentMs + ms)
        case StretchState.Settled(_)      => t.copy(settledMs = t.settledMs + ms)
        case StretchState.GivenAway(_)    => t.copy(givenAwayMs = t.givenAwayMs + ms)
    }

  /** The keys of every stretch "everything unbilled" takes: the default draft. */
  def unbilledKeys(stretches: Seq[LedgerStretch]): Set[String] =
    stretches.filter(_.state.unbilledByDefault).map(_.key).toSet

/** How a caller picks the stretches of a draft: the keys it ticked, or everything unbilled. */
enum DraftPick:
  case Keys(keys: Set[String])
  case AllUnbilled

  def keysOn(stretches: Seq[LedgerStretch]): Set[String] =
    this match
      case Keys(keys)  => keys
      case AllUnbilled => Ledger.unbilledKeys(stretches)

  /** `["k1", "k2"]` or `"all"`. */
  def encode: Wire =
    this match
      case Keys(keys)  => Wire.strings(keys)
      case AllUnbilled => Wire.Str("all")

object DraftPick:
  def decode(value: Wire): Option[DraftPick] =
    value match
      case Wire.Str("all") => Some(AllUnbilled)
      case Wire.Arr(items) => Some(Keys(items.flatMap(_.asStr).toSet))
      case _               => None
