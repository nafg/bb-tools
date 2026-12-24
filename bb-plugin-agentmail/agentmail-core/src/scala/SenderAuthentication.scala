package agentmailcore

/** Whether an email's sender is proven, as AgentMail judged it. */
object SenderAuthentication:
  /** A warning for an email AgentMail labeled `unauthenticated`, quoting `verdicts`; None for an email without that
    * label. `verdicts` are AgentMail's results by mechanism, such as `"SPF" -> "none"`, in the order to show them.
    */
  def warning(labels: Seq[String], verdicts: Seq[(String, String)]): Option[String] =
    Option.when(labels.contains("unauthenticated")) {
      val quoted =
        if verdicts.isEmpty then ""
        else verdicts.map((mechanism, verdict) => s"$mechanism: $verdict").mkString(" (", ", ", ")")
      s"Warning: AgentMail labeled this email unauthenticated$quoted. Its sender could be faked: nothing confirms it came from the address it shows."
    }
