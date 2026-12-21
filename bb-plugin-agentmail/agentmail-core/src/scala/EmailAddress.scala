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

  /** The display name before the address in `field`, without surrounding quotes; None when there is none. */
  def displayName(field: String): Option[String] =
    field.lastIndexOf('<') match
      case -1    => None
      case start => Some(field.substring(0, start).trim.stripPrefix("\"").stripSuffix("\"").trim).filter(_.nonEmpty)

  /** What to call whoever `field` addresses: the display name, else the address, else the field as it is. */
  def label(field: String): String =
    displayName(field).orElse(bare(field)).getOrElse(field.trim)

  /** One field for each address in `fields`, in the order the addresses first appear: the first that names it, else
    * the first. Leaves out fields that hold no address, and the addresses in `excluded`, which must be bare.
    */
  def distinct(fields: Seq[String], excluded: Set[String]): List[String] =
    val byAddress = fields.flatMap(field => bare(field).filterNot(excluded).map(_ -> field))
    byAddress
      .map(_._1)
      .distinct
      .map { address =>
        val forAddress = byAddress.collect { case (`address`, field) => field }
        forAddress.find(displayName(_).nonEmpty).getOrElse(forAddress.head)
      }
      .toList

  /** The addresses typed in `text`, as fields: separated by commas, semicolons or line breaks, except inside quotes or
    * angle brackets, or by spaces between bare addresses.
    */
  def splitList(text: String): List[String] =
    val pieces = List.newBuilder[String]
    val current = new StringBuilder
    var quoted = false
    var bracketed = false
    text.foreach { c =>
      if c == '"' && !bracketed then quoted = !quoted
      else if c == '<' && !quoted then bracketed = true
      else if c == '>' && !quoted then bracketed = false
      if (c == ',' || c == ';' || c == '\n') && !quoted && !bracketed then
        pieces += current.result()
        current.clear()
      else current += c
    }
    pieces += current.result()
    pieces.result().map(_.trim).filter(_.nonEmpty).flatMap { piece =>
      if piece.contains('<') || piece.contains('"') then List(piece) else piece.split("\\s+").toList
    }
