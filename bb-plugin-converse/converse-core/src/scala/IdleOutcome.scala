package conversecore

/** Whether a thread that went idle still owes the user a reply. */
enum IdleOutcome:
  /** A message of the user's came after the agent's latest one, as when
    * speech arrived while the turn was finishing; the agent answers it in a
    * turn of its own.
    */
  case Unanswered

  /** Nothing of the user's is left without a reply after it. */
  case Answered

object IdleOutcome:
  /** `latestReplySeq` and `latestUserMessageSeq` are where the agent's and the
    * user's newest messages sit in the thread, if it has them.
    */
  def of(latestReplySeq: Option[Long], latestUserMessageSeq: Option[Long]): IdleOutcome =
    if latestUserMessageSeq.exists(user => latestReplySeq.forall(_ < user)) then Unanswered else Answered
