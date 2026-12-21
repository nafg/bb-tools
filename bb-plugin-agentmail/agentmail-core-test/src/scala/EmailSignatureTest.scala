package agentmailcore

class EmailSignatureTest extends munit.FunSuite:
  test("the signature starts after the standard delimiter line, which belongs to neither part"):
    assertEquals(
      EmailSignature.splitPlainText("Will do.\n\n-- \nPat Doe\nOperations Manager"),
      ("Will do.", Some("Pat Doe\nOperations Manager"))
    )

  test("AgentMail's footer after its -- line is the signature"):
    assertEquals(
      EmailSignature.splitPlainText("Please make sure the fix covers it.\n\n--\nSent via AgentMail"),
      ("Please make sure the fix covers it.", Some("Sent via AgentMail"))
    )

  test("AgentMail's footer without a delimiter line starts the signature"):
    assertEquals(
      EmailSignature.splitPlainText("The Workspace ID is 1817.\nSent via AgentMail\n<https://agentmail.to?utm_source=x>"),
      ("The Workspace ID is 1817.", Some("Sent via AgentMail\n<https://agentmail.to?utm_source=x>"))
    )

  test("text without a signature line, or with nothing before it, is all body"):
    assertEquals(EmailSignature.splitPlainText("Yes, that works."), ("Yes, that works.", None))
    assertEquals(EmailSignature.splitPlainText("-- \nPat Doe"), ("-- \nPat Doe", None))
