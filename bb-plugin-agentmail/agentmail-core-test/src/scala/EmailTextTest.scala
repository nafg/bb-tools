package agentmailcore

class EmailTextTest extends munit.FunSuite:
  test("the extracted text stands for the message, and says the quoted history was left out"):
    val whole = "Will do.\n\nOn Sun, Dec 13, Agent <agent@mail.example> wrote:\n> Could you ask them to text START?"
    assertEquals(EmailText.newPart(whole, "Will do."), ("Will do.", true))

  test("with nothing extracted, the whole text stands, and nothing was left out"):
    assertEquals(EmailText.newPart("Will do.", ""), ("Will do.", false))
    assertEquals(EmailText.newPart("Will do.", "  \n"), ("Will do.", false))

  test("an extraction that is the whole text, give or take surrounding whitespace, leaves nothing out"):
    assertEquals(EmailText.newPart("Will do.\n", "Will do."), ("Will do.", false))
