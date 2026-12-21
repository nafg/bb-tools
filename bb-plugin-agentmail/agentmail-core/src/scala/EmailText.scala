package agentmailcore

object EmailText:
  /** A message's text without the quoted history AgentMail found in it (`extracted`), and whether that leaves
    * anything of `whole` out. All of `whole` when AgentMail extracted nothing.
    */
  def newPart(whole: String, extracted: String): (String, Boolean) =
    if extracted.isBlank then (whole, false) else (extracted, extracted.strip != whole.strip)
