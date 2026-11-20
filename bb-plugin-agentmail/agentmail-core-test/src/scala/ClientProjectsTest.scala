package agentmailcore

class ClientProjectsTest extends munit.FunSuite:
  private val clients = Map(
    "clientco.example"       -> "proj_clientco",
    "ljones@partner.example"    -> "proj_clientco",
    "acme.example"           -> "proj_acme",
    "pat@acme.example"    -> "proj_pat",
    "tickets.telvendor.example"  -> "proj_telvendor"
  )

  test("an address or a domain is listed under its lowercase bare form"):
    assertEquals(ClientProjects.key("Lee Jones <LJones@Partner.example>"), Some("ljones@partner.example"))
    assertEquals(ClientProjects.key(" ClientCo.example "), Some("clientco.example"))
    assertEquals(ClientProjects.key("@clientco.example"), Some("clientco.example"))

  test("something that is neither an address nor a domain is not listed"):
    assertEquals(ClientProjects.key("clientco"), None)
    assertEquals(ClientProjects.key("client co.example"), None)
    assertEquals(ClientProjects.key(""), None)

  test("a sender at a listed domain is that project's client"):
    assertEquals(
      ClientProjects.projectFor("Dana Smith <dsmith@clientco.example>", Nil, clients),
      Some("proj_clientco")
    )

  test("a listed address outranks its listed domain"):
    assertEquals(ClientProjects.projectFor("pat@acme.example", Nil, clients), Some("proj_pat"))
    assertEquals(ClientProjects.projectFor("robin@acme.example", Nil, clients), Some("proj_acme"))

  test("a listed domain covers its subdomains, but a listed subdomain does not cover its parent"):
    assertEquals(ClientProjects.projectFor("someone@mail.clientco.example", Nil, clients), Some("proj_clientco"))
    assertEquals(ClientProjects.projectFor("tech@telvendor.example", Nil, clients), None)

  test("a domain that only ends with a listed domain's text is not covered"):
    assertEquals(ClientProjects.projectFor("someone@notclientco.example", Nil, clients), None)

  test("an unlisted sender's message goes by the other addresses on it when they agree"):
    // The user wrote, copying the agent inbox, to the clients on the thread.
    assertEquals(
      ClientProjects.projectFor(
        "Jan Doe <jan@example.com>",
        Seq("Dana Smith <dsmith@clientco.example>", "ljones@partner.example", "agent@agentmail.to"),
        clients
      ),
      Some("proj_clientco")
    )

  test("other addresses listed for different projects decide nothing"):
    assertEquals(
      ClientProjects.projectFor("jan@example.com", Seq("dsmith@clientco.example", "robin@acme.example"), clients),
      None
    )

  test("a listed sender decides even when the other addresses disagree"):
    assertEquals(
      ClientProjects.projectFor("robin@acme.example", Seq("dsmith@clientco.example"), clients),
      Some("proj_acme")
    )

  test("a message with no listed address is for no project"):
    assertEquals(ClientProjects.projectFor("stranger@example.com", Seq("other@example.org"), clients), None)
