package agentmailcore

/** The project an inbound message is for, by the user's list of clients: each entry an email address or a domain,
  * listed as a client of one project. Lists are keyed by [[ClientProjects.key]].
  */
object ClientProjects:
  /** The key `entry` is listed under: a bare address, lowercased, for an address (bare or `Name <a@b.com>`); a
    * domain, lowercased and without a leading `@`, for a domain. None when it is neither.
    */
  def key(entry: String): Option[String] =
    val trimmed = entry.trim
    if trimmed.drop(1).contains('@') then EmailAddress.bare(trimmed)
    else
      val domain = trimmed.stripPrefix("@").toLowerCase
      val labels = domain.split('.').toList
      Some(domain).filter(_ =>
        labels.sizeIs >= 2 && labels.forall(l => l.nonEmpty && l.forall(c => c.isLetterOrDigit || c == '-'))
      )

  /** The project of the most specific entry for `address` (bare, lowercase): the address itself, else the longest
    * listed domain that is its domain or a parent of it. A listed subdomain does not cover its parent.
    */
  def projectOf(address: String, clients: Map[String, String]): Option[String] =
    clients.get(address).orElse {
      val domain = EmailAddress.domain(address)
      clients
        .filter((listed, _) => !listed.contains('@') && (domain == listed || domain.endsWith("." + listed)))
        .maxByOption((listed, _) => listed.length)
        .map(_._2)
    }

  /** The project a message is for: the sender's, when the sender is listed; else the one project the message's other
    * addresses are listed for, when all of those that are listed agree. `sender` and `others` are message fields,
    * bare or with a display name.
    */
  def projectFor(sender: String, others: Seq[String], clients: Map[String, String]): Option[String] =
    EmailAddress.bare(sender).flatMap(projectOf(_, clients)).orElse {
      others.flatMap(EmailAddress.bare).flatMap(projectOf(_, clients)).distinct match
        case Seq(only) => Some(only)
        case _         => None
    }
