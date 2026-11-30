package conversecore

/** A stretch of a recording, in seconds from its start. */
final case class Span(startSec: Double, endSec: Double):
  def seconds: Double = endSec - startSec

  def covers(other: Span): Boolean = startSec <= other.startSec && endSec >= other.endSec

/** One window of a recording as the speaker service describes it: how loud
  * it is, and how closely its voice matches the user's (cosine similarity to
  * the voice profile, 1 for the same voice).
  */
final case class SpeakerWindow(span: Span, dbfs: Double, voiceMatch: Double)

/** What to do with a recording, judged by whose voice is in it. */
enum SpeakerVerdict:
  /** Nothing in it is clearly someone else's voice. */
  case Kept

  /** Some of it is someone else's voice: only `keep` is transcribed. */
  case Cut(keep: List[Span], dropped: List[Span])

  /** None of it sounds like the user: it is not delivered. */
  case SetAside

/** How a stored recording fared in the speaker check, as its column stores it. */
enum SpeakerCheck(val code: String):
  case Kept       extends SpeakerCheck("kept")
  case Cut        extends SpeakerCheck("cut")
  case SetAside   extends SpeakerCheck("set-aside")
  /** Not checked: the check was off, there was no voice profile yet, or the
    * speaker service could not be reached. Delivered whole.
    */
  case Unchecked  extends SpeakerCheck("unchecked")
  /** Set aside, then sent by the user. */
  case SentAnyway extends SpeakerCheck("sent-anyway")

object SpeakerCheck:
  def fromCode(code: String | Null): Option[SpeakerCheck] = values.find(_.code == code)

  def of(verdict: SpeakerVerdict): SpeakerCheck = verdict match
    case SpeakerVerdict.Kept      => Kept
    case _: SpeakerVerdict.Cut    => Cut
    case SpeakerVerdict.SetAside  => SetAside

object SpeakerGate:
  /** A window quieter than this holds too little sound to tell whose voice it
    * is: silence matches nobody's voice.
    */
  val SilentBelowDbfs = -55.0

  /** A stretch of someone else's voice shorter than this is kept: cutting it
    * would more likely clip the user's words than save anything.
    */
  val ShortestDroppedSeconds = 2.0

  private val Epsilon = 1e-6

  /** The verdict on a recording of `durationSec` seconds described by
    * `windows`, a window being someone else's voice when its match is below
    * `threshold`. A stretch counts as someone else's only when every window
    * over it with sound in it does, so the user gets the benefit of the doubt
    * wherever their voice is near.
    */
  def verdict(windows: Seq[SpeakerWindow], durationSec: Double, threshold: Double): SpeakerVerdict =
    val judged = windows.filter(_.dbfs >= SilentBelowDbfs)
    val bounds =
      (Seq(0.0, durationSec) ++ windows.flatMap(w => Seq(w.span.startSec, w.span.endSec)))
        .filter(b => b >= 0 && b <= durationSec)
        .sorted
        .foldLeft(Vector.empty[Double])((acc, b) => if acc.lastOption.exists(b - _ < Epsilon) then acc else acc :+ b)
    val pieces = bounds.zip(bounds.drop(1)).map(Span.apply)
    def judging(piece: Span) = judged.filter(_.span.covers(piece))
    val othersPieces = pieces.filter { piece =>
      val over = judging(piece)
      over.nonEmpty && over.forall(_.voiceMatch < threshold)
    }
    val dropped = merged(othersPieces).filter(_.seconds >= ShortestDroppedSeconds)
    if dropped.isEmpty then SpeakerVerdict.Kept
    else
      val usersLeft = pieces.exists(piece => judging(piece).nonEmpty && !dropped.exists(_.covers(piece)))
      if !usersLeft then SpeakerVerdict.SetAside
      else SpeakerVerdict.Cut(complement(dropped, durationSec), dropped)

  /** Touching spans joined; `spans` in order. */
  private def merged(spans: Seq[Span]): List[Span] =
    spans.foldLeft(List.empty[Span]) {
      case (last :: rest, next) if next.startSec - last.endSec < Epsilon => Span(last.startSec, next.endSec) :: rest
      case (acc, next)                                                   => next :: acc
    }.reverse

  /** What of 0 to `durationSec` is outside `dropped`, which is in order. */
  private def complement(dropped: List[Span], durationSec: Double): List[Span] =
    val edges = 0.0 +: dropped.flatMap(d => Seq(d.startSec, d.endSec)) :+ durationSec
    edges.grouped(2).collect { case Seq(start, end) if end - start > Epsilon => Span(start, end) }.toList
