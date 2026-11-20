package agentmailcore

class UnthreadedReplyTest extends munit.FunSuite:
  private def known(
      id: String,
      subject: String,
      correspondents: Set[String],
      createdAt: Long = 0,
      bbThreadId: String = "thr_a"
  ) = KnownEmailThread(id, bbThreadId, subject, correspondents, createdAt)

  // From the inbox: the email sent to Telvendor, and two unrelated sent threads.
  private val telvendor = known(
    "d8fa601d",
    "URGENT: dashboard.example.net down since ~8:00 AM ET, nightly sync offline",
    Set("tech@telvendor.example", "pat@acme.example", "robin@acme.example"),
    bbThreadId = "thr_a4sv7isk63"
  )
  private val entrance = known(
    "93f2b3d9",
    "URGENT: uploads from the branch office (Room 10, #512) not reaching storage since ~1:25 PM ET today",
    Set("support@othervendor.example"),
    bbThreadId = "thr_7ky7ikamze"
  )
  private val proposal =
    known("0fbeda1d", "Exports via Telvendor and the export history view: two questions", Set("robin@acme.example"))
  private val inbox = List(telvendor, entrance, proposal)

  test("a ticket system's reply, from another address at a subdomain and with the ticket number first, finds the sent thread"):
    assertEquals(
      UnthreadedReply.findOriginal(
        "Ticket #1000417: URGENT: dashboard.example.net down since ~8:00 AM ET, nightly sync offline",
        "Telvendor Technical Support <tech@tickets.telvendor.example>",
        inbox
      ),
      Some(telvendor)
    )

  test("a Re: reply sent without reply headers, from a colleague of the recipient, finds the sent thread"):
    assertEquals(
      UnthreadedReply.findOriginal(
        "Re: URGENT: uploads from the branch office (Room 10, #512) not reaching storage since ~1:25 PM ET today",
        "Chris Doe <chris@othervendor.example>",
        inbox
      ),
      Some(entrance)
    )

  test("a reply from a cc'd correspondent's domain finds the sent thread"):
    assertEquals(
      UnthreadedReply.findOriginal(
        "Re: URGENT: dashboard.example.net down since ~8:00 AM ET, nightly sync offline",
        "someone@acme.example",
        inbox
      ),
      Some(telvendor)
    )

  test("a matching subject from a domain the thread never corresponded with matches nothing"):
    assertEquals(
      UnthreadedReply.findOriginal(
        "Ticket #1: URGENT: dashboard.example.net down since ~8:00 AM ET, nightly sync offline",
        "help@example.com",
        inbox
      ),
      None
    )

  test("mail from a correspondent's domain whose subject doesn't contain the thread's matches nothing"):
    assertEquals(UnthreadedReply.findOriginal("Telvendor Quality Control", "Sam Lee <sam@telvendor.example>", inbox), None)

  test("subjects are compared word by word, ignoring case and punctuation"):
    val plan = known("t1", "Art show plan", Set("a@example.com"))
    assertEquals(UnthreadedReply.findOriginal("Re: smart show planning", "a@example.com", List(plan)), None)
    assertEquals(UnthreadedReply.findOriginal("[#12] ART -- show; plan!", "a@example.com", List(plan)), Some(plan))

  test("a subject of fewer than three words, not counting leading reply markers, never matches"):
    val short = known("t1", "Re: Quick question", Set("a@example.com"))
    assertEquals(UnthreadedReply.findOriginal("Re: Quick question", "a@example.com", List(short)), None)
    val threeWords = known("t2", "Re: Fwd: Quick question today", Set("a@example.com"))
    assertEquals(UnthreadedReply.findOriginal("Re: Quick question today", "a@example.com", List(threeWords)), Some(threeWords))

  test("when several threads match, the longest subject wins, then the most recent thread"):
    val general  = known("general", "Invoice for October work", Set("a@example.com"), createdAt = 30)
    val specific = known("specific", "Invoice for October work: second reminder", Set("a@example.com"), createdAt = 10)
    val again    = known("again", "Invoice for October work: second reminder", Set("a@example.com"), createdAt = 20)
    assertEquals(
      UnthreadedReply.findOriginal(
        "Re: Invoice for October work: second reminder",
        "a@example.com",
        List(general, specific, again)
      ),
      Some(again)
    )

  test("a sender field without an address matches nothing"):
    assertEquals(
      UnthreadedReply.findOriginal(
        "Re: Exports via Telvendor and the export history view: two questions",
        "undisclosed-recipients",
        inbox
      ),
      None
    )

  test("bare addresses are taken from display forms and lowercased"):
    assertEquals(EmailAddress.bare("Telvendor Technical Support <Tech@Tickets.Telvendor.example>"), Some("tech@tickets.telvendor.example"))
    assertEquals(EmailAddress.bare("\"Doe, Jan <x>\" <jan@agentmail.to>"), Some("jan@agentmail.to"))
    assertEquals(EmailAddress.bare(" robin@acme.example "), Some("robin@acme.example"))
    assertEquals(EmailAddress.bare(""), None)
    assertEquals(EmailAddress.bare("Undisclosed recipients <>"), None)

  test("domains are related when equal or one is a subdomain of the other, not when they only share a suffix"):
    assert(EmailAddress.sameOrSubdomain("tickets.telvendor.example", "telvendor.example"))
    assert(EmailAddress.sameOrSubdomain("telvendor.example", "tickets.telvendor.example"))
    assert(EmailAddress.sameOrSubdomain("telvendor.example", "telvendor.example"))
    assert(!EmailAddress.sameOrSubdomain("nottelvendor.example", "telvendor.example"))
    assert(!EmailAddress.sameOrSubdomain("tickets.telvendor.example", "support.telvendor.example"))
