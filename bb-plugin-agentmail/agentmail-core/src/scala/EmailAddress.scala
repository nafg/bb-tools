package agentmailcore

/** Email addresses as message fields hold them: bare (`a@b.com`) or after a display name (`Name <a@b.com>`). */
object EmailAddress:
  /** The address in `field`, lowercased; None when the field holds no address. */
  def bare(field: String): Option[String] =
    val address = field.lastIndexOf('<') match
      case -1 => field
      case start =>
        val end = field.indexOf('>', start)
        if end < 0 then field.substring(start + 1) else field.substring(start + 1, end)
    Some(address.trim.toLowerCase).filter { a =>
      val at = a.lastIndexOf('@')
      at > 0 && at < a.length - 1
    }

  /** The domain of a bare address. */
  def domain(address: String): String = address.substring(address.lastIndexOf('@') + 1)

  /** Whether the domains are equal or one is a subdomain of the other, as tickets.telvendor.example is of telvendor.example.
    * Sibling subdomains are not related.
    */
  def sameOrSubdomain(a: String, b: String): Boolean =
    a == b || a.endsWith("." + b) || b.endsWith("." + a)
