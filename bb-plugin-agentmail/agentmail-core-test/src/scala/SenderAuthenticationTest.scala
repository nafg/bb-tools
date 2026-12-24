package agentmailcore

class SenderAuthenticationTest extends munit.FunSuite:
  test("an email labeled unauthenticated gets a warning that quotes its verdicts"):
    assertEquals(
      SenderAuthentication.warning(
        List("received", "unread", "unauthenticated"),
        List("SPF" -> "none", "DKIM" -> "none", "DMARC" -> "none")
      ),
      Some(
        "Warning: AgentMail labeled this email unauthenticated (SPF: none, DKIM: none, DMARC: none). Its sender could be faked: nothing confirms it came from the address it shows."
      )
    )

  test("without verdicts the warning still says the sender could be faked"):
    assertEquals(
      SenderAuthentication.warning(List("unauthenticated"), Nil),
      Some(
        "Warning: AgentMail labeled this email unauthenticated. Its sender could be faked: nothing confirms it came from the address it shows."
      )
    )

  test("an email without the label gets no warning, whatever its verdicts"):
    assertEquals(SenderAuthentication.warning(List("received", "unread"), List("DMARC" -> "fail")), None)
