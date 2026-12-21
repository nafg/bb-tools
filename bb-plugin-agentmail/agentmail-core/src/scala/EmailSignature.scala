package agentmailcore

/** Where a plain-text email body's signature starts. */
object EmailSignature:
  private def startsSignature(line: String): Boolean =
    line == "--" || line == "-- " || line.startsWith("Sent via AgentMail")

  /** `text` divided into what comes before its signature and the signature, from the first line that is the
    * standard `-- ` delimiter (or `--`) or AgentMail's "Sent via AgentMail" footer. A delimiter line itself belongs
    * to neither. Without such a line, or with nothing before it, all of `text` is the body.
    */
  def splitPlainText(text: String): (String, Option[String]) =
    val lines = text.linesIterator.toVector
    lines.indexWhere(startsSignature) match
      case -1 => (text, None)
      case start =>
        val body = lines.take(start).mkString("\n").stripTrailing
        if body.isBlank then (text, None)
        else
          val signatureLines = if lines(start).startsWith("--") then lines.drop(start + 1) else lines.drop(start)
          (body, Some(signatureLines.mkString("\n").strip).filter(_.nonEmpty))
