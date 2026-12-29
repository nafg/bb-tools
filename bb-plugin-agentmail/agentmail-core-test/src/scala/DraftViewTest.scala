package agentmailcore

class DraftViewTest extends munit.FunSuite:
  private val draft = DraftView(
    draftId = "d1",
    to = List("Pat <pat@client.example>"),
    cc = Nil,
    bcc = Nil,
    subject = "Quote",
    text = "Here is the quote.",
    html = "<p>Here is the quote.</p>",
    attachments = List(DraftAttachment("quote.pdf", "a1")),
    inReplyTo = ""
  )

  test("the same content hashes the same, as 16 hex digits"):
    assertEquals(draft.hash, draft.copy().hash)
    assert(draft.hash.matches("[0-9a-f]{16}"), draft.hash)

  test("the hash is fixed by the content alone, the same on every platform"):
    assertEquals(draft.hash, "d3b2e9ea169c236e")

  test("a change to any recipient, the subject, either body or the attachments changes the hash"):
    val changed = List(
      draft.copy(to = List("pat@client.example")),
      draft.copy(cc = List("lee@client.example")),
      draft.copy(bcc = List("lee@client.example")),
      draft.copy(subject = "Quote v2"),
      draft.copy(text = "Here is the new quote."),
      draft.copy(html = "<p>Here is the new quote.</p>"),
      draft.copy(attachments = Nil),
      draft.copy(attachments = List(DraftAttachment("quote.pdf", "a2")))
    )
    changed.foreach(d => assertNotEquals(d.hash, draft.hash, d))
    assertEquals(changed.map(_.hash).distinct.size, changed.size)

  test("text moved from one field to the next changes the hash"):
    assertNotEquals(draft.copy(subject = "ab", text = "").hash, draft.copy(subject = "a", text = "b").hash)
    assertNotEquals(draft.copy(to = List("a", "b")).hash, draft.copy(to = List("a\nb")).hash)

  test("the description gives the hash, the recipients, subject, attachments and the whole body"):
    assertEquals(
      draft.copy(cc = List("lee@client.example"), text = "Here is the quote.\n\nThanks").describe,
      s"""Draft d1, pending the user's review. NOT SENT.
         |Hash: ${draft.copy(cc = List("lee@client.example"), text = "Here is the quote.\n\nThanks").hash}
         |To: Pat <pat@client.example>
         |Cc: lee@client.example
         |Subject: Quote
         |Attachments: quote.pdf
         |
         |Body:
         |Here is the quote.
         |
         |Thanks""".stripMargin
    )

  test("a reply draft names the message it answers"):
    assert(draft.copy(inReplyTo = "m1").describe.contains("\nIn reply to message: m1\n"))

  test("a refused update says so and gives the draft as it is now with its hash"):
    val report = DraftView.changedReport("0000000000000000", draft)
    assert(report.startsWith("Draft d1 was NOT updated: it no longer matches hash 0000000000000000."), report)
    assert(report.contains(s"pass its hash ${draft.hash}."), report)
    assert(report.endsWith(draft.describe), report)
