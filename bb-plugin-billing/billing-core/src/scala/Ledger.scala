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

/** A span of a thread's recording that one submission covers: when `billed`, exactly time it sent to Zoho. */
final case class CoveredBy(submissionId: String, billed: Boolean, span: Span)

/** Which stretch of a thread's ledger: the one that starts there. Its end is left out, since the stretch the user is in
  * still grows.
  */
final case class StretchId(threadId: String, start: Long):
  /** `thread|start` */
  def text: String = s"$threadId|$start"

object StretchId:
  /** Reads [[StretchId.text]], and a stretch's whole key, `thread|start|end`, too. */
  def parse(text: String): Option[StretchId] =
    text.split('|') match
      case Array(thread, start, _*) if thread.nonEmpty => start.toLongOption.map(StretchId(thread, _))
      case _                                           => None

/** One stretch of the ledger: a piece of a thread's recording in one state, with who has each part of its time. The
  * time that is not its thread's to bill says nothing of the state: a stretch is sent when all that was its thread's is.
  */
final case class LedgerStretch private[billingcore] (window: Window, state: StretchState, parts: Vector[Held]):
  def key: String   = window.key
  def id: StretchId = StretchId(window.threadId, window.start)

  /** The time in it that is its thread's own, in order: what a submission of it bills. */
  val own: Vector[Span] =
    Ranges.union(parts.collect {
      case Held(s, e, Holder.Unsent(t)) if t == window.threadId => (s, e)
      case Held(s, e, Holder.Sent(t)) if t == window.threadId   => (s, e)
    }).map((s, e) => Span(window.threadId, s, e))

  def ownMs: Long       = own.map(_.durationMs).sum
  def undecidedMs: Long = parts.filter(_.holder == Holder.Undecided).map(_.durationMs).sum

  /** What nobody bills of it. */
  def nobodyMs: Long = parts.filter(_.holder == Holder.Nobody).map(_.durationMs).sum

  /** What each other thread has of it. */
  val others: Map[String, Long] =
    parts.collect {
      case p @ Held(_, _, Holder.Unsent(t)) if t != window.threadId => t -> p.durationMs
      case p @ Held(_, _, Holder.Sent(t)) if t != window.threadId   => t -> p.durationMs
    }.groupMapReduce(_._1)(_._2)(_ + _)

  /** The time of it that is its own thread's to bill, or may yet be. */
  def keptMs: Long  = ownMs + undecidedMs
  def givenMs: Long = nobodyMs + others.values.sum

object Ledger:
  /** The ledger's stretches of `windows`: each is cut where its thread's own time goes from one state to another. Time
    * in it that is not the thread's stays with what comes before it, or else after. `covering` and `struck` are the
    * submissions and the strike-outs; `traces` is the Zoho timer evidence per thread.
    */
  def of(
    windows: Seq[Window],
    ownership: Ownership,
    covering: Seq[CoveredBy],
    struck: Coverage,
    traces: Map[String, Seq[ZohoTrace]]): Vector[LedgerStretch] =
    val coveringOf = covering.groupBy(_.span.threadId)
    windows.toVector.flatMap { w =>
      val covers = coveringOf.getOrElse(w.threadId, Nil).filter(c => c.span.start < w.end && c.span.end > w.start)
      val out    = struck.spans.getOrElse(w.threadId, Vector.empty)
      val edges  = (covers.map(_.span) ++ out).flatMap(s => Seq(s.start, s.end)).distinct.sorted
      val parts  = ownership.of(w.threadId, w.day, w.start, w.end).flatMap { p =>
        val cuts = p.start +: edges.filter(t => t > p.start && t < p.end) :+ p.end
        cuts.zip(cuts.drop(1)).map((s, e) => p.copy(start = s, end = e))
      }
      def covered(p: Held, billed: Boolean) =
        covers.find(c => c.billed == billed && c.span.start <= p.start && p.end <= c.span.end).map(_.submissionId)
      // The state of a part that is the thread's own or may yet be; none of one that is not.
      def stateOf(p: Held): Option[(StretchState, Held)] =
        covered(p, billed = true) match
          case Some(id) => Some(StretchState.Sent(id) -> p.copy(holder = Holder.Sent(w.threadId)))
          case None     =>
            p.holder match
              case Holder.Unsent(w.threadId) | Holder.Undecided =>
                val state = covered(p, billed = false).map(StretchState.Settled(_)).getOrElse(
                  if out.exists(o => o.start <= p.start && p.end <= o.end) then StretchState.LeftOut else StretchState.Unbilled
                )
                Some(state -> p)
              case _                                            => None
      val runs   = parts.foldLeft(Vector.empty[(Option[StretchState], Vector[Held])]) { (acc, p) =>
        (acc.lastOption, stateOf(p)) match
          case (Some((state, held)), None)                                                       => acc.init :+ (state, held :+ p)
          case (Some((state, held)), Some((own, part))) if state.forall(_ == own)                => acc.init :+ (Some(own), held :+ part)
          case (_, own)                                                                          => acc :+ (own.map(_._1), Vector(own.fold(p)(_._2)))
      }
      runs.map { (state, held) =>
        val window = w.copy(start = held.head.start, end = held.last.end)
        val whole  = LedgerStretch(window, StretchState.Unbilled, held)
        whole.copy(state = state match
          case None                        => StretchState.GivenAway(whole.others.keySet)
          case Some(StretchState.Unbilled) =>
            traces.getOrElse(w.threadId, Nil).find(_.touches(window.start, window.end))
              .fold(StretchState.Unbilled)(StretchState.InZohoByHand(_))
          case Some(other)                 => other
        )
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
        case StretchState.GivenAway(_)    => t
    }

/** How a caller picks the stretches of a draft: the ones it names, or everything unbilled. */
enum DraftPick:
  case These(stretches: Set[StretchId])
  case AllUnbilled

  /** What it picks of `stretches`: only what a draft may include. */
  def of(stretches: Vector[LedgerStretch]): Vector[LedgerStretch] =
    this match
      case These(ids)  => stretches.filter(l => l.state.draftable && ids(l.id))
      case AllUnbilled => stretches.filter(_.state.unbilledByDefault)

  /** `["thread|start", …]` or `"all"`. */
  def encode: Wire =
    this match
      case These(ids)  => Wire.strings(ids.map(_.text).toVector.sorted)
      case AllUnbilled => Wire.Str("all")

object DraftPick:
  def decode(value: Wire): Option[DraftPick] =
    value match
      case Wire.Str("all") => Some(AllUnbilled)
      case Wire.Arr(items) =>
        val ids = items.map(_.asStr.flatMap(StretchId.parse))
        Option.when(ids.forall(_.nonEmpty))(These(ids.flatten.toSet))
      case _               => None
