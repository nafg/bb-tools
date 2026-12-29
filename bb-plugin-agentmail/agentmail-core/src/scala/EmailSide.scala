package agentmailcore

/** Whose message one is in a conversation: the user's side's, or someone else's, who may be waiting for a reply. */
enum EmailSide:
  case User, Others

object EmailSide:
  /** The user's side is this inbox and the user's own addresses. An unauthenticated message is never taken to be from
    * one of the user's own addresses, since its sender could be faked. `inbox` and `ownAddresses` must be bare.
    */
  def of(from: String, labels: Seq[String], inbox: String, ownAddresses: Set[String]): EmailSide =
    val sender = EmailAddress.bare(from)
    if labels.contains("sent") || sender.contains(inbox) then User
    else if sender.exists(ownAddresses) && !labels.contains("unauthenticated") then User
    else Others
