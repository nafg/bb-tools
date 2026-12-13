package conversecore

/** A move the user asks for within the reply being spoken, which is spoken a
  * piece at a time (a sentence, or a part of a long one).
  */
enum ReplyMove:
  /** Back to the start of the piece playing, or to the piece before it when
    * that one has only just started or none is playing: pressed again at
    * once, it keeps going back.
    */
  case Back

  /** On to the next piece. */
  case Forward

  /** Past the rest of the reply, on to the next one waiting, if any. */
  case NextReply

object ReplyMove:
  /** How long a piece must have played for Back to start it over rather than
    * go to the one before it.
    */
  val BackRestartsAfterMs = 2000.0

  /** The piece to go on from after `move`, given the piece `current` that is
    * playing or about to, and how long it has played if it is playing; at or
    * past `pieces` means the reply is done.
    */
  def target(move: ReplyMove, current: Int, pieces: Int, playedMs: Option[Double]): Int = move match
    case Forward   => current + 1
    case NextReply => pieces
    case Back      => if playedMs.exists(_ >= BackRestartsAfterMs) then current else (current - 1).max(0)
