package agentmailcore

class EmailSideTest extends munit.FunSuite:
  private def side(from: String, labels: String*): EmailSide =
    EmailSide.of(from, labels, inbox = "agent@agentmail.to", ownAddresses = Set("me@example.com"))

  test("an email the user sent from their own address counts as the user's side, however the address is written"):
    assertEquals(side("Me Myself <Me@Example.com>", "received"), EmailSide.User)

  test("an unauthenticated email claiming to be from the user can't pass for the user's reply"):
    assertEquals(side("Me Myself <me@example.com>", "received", "unauthenticated"), EmailSide.Others)

  test("an email whose sender only names the user or the inbox is someone else's"):
    assertEquals(side("\"me@example.com via agent@agentmail.to\" <client@other.example>", "received"), EmailSide.Others)
