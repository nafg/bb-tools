package agentmailcore

class ClientProjectsTest extends munit.FunSuite:
  private val clients = Map(
    "dialarebbi.com"       -> "proj_dial",
    "ynadiv@corpit.xyz"    -> "proj_dial",
    "lrbcol.org"           -> "proj_lrbcol",
    "efraim@lrbcol.org"    -> "proj_efraim",
    "tickets.jivetel.com"  -> "proj_jivetel"
  )

  test("an address or a domain is listed under its lowercase bare form"):
    assertEquals(ClientProjects.key("Joseph Nadiv <YNadiv@Corpit.xyz>"), Some("ynadiv@corpit.xyz"))
    assertEquals(ClientProjects.key(" DialARebbi.com "), Some("dialarebbi.com"))
    assertEquals(ClientProjects.key("@dialarebbi.com"), Some("dialarebbi.com"))

  test("something that is neither an address nor a domain is not listed"):
    assertEquals(ClientProjects.key("dialarebbi"), None)
    assertEquals(ClientProjects.key("dial a rebbi.com"), None)
    assertEquals(ClientProjects.key(""), None)

  test("a sender at a listed domain is that project's client"):
    assertEquals(
      ClientProjects.projectFor("Yitzchok Goldsmith <ygoldsmith@dialarebbi.com>", Nil, clients),
      Some("proj_dial")
    )

  test("a listed address outranks its listed domain"):
    assertEquals(ClientProjects.projectFor("efraim@lrbcol.org", Nil, clients), Some("proj_efraim"))
    assertEquals(ClientProjects.projectFor("yehudah@lrbcol.org", Nil, clients), Some("proj_lrbcol"))

  test("a listed domain covers its subdomains, but a listed subdomain does not cover its parent"):
    assertEquals(ClientProjects.projectFor("someone@mail.dialarebbi.com", Nil, clients), Some("proj_dial"))
    assertEquals(ClientProjects.projectFor("tech@jivetel.com", Nil, clients), None)

  test("a domain that only ends with a listed domain's text is not covered"):
    assertEquals(ClientProjects.projectFor("someone@notdialarebbi.com", Nil, clients), None)

  test("an unlisted sender's message goes by the other addresses on it when they agree"):
    // The user wrote, copying the agent inbox, to the clients on the thread.
    assertEquals(
      ClientProjects.projectFor(
        "Naftoli Gugenheim <naftoligug@gmail.com>",
        Seq("Yitzchok Goldsmith <ygoldsmith@dialarebbi.com>", "ynadiv@corpit.xyz", "agent@agentmail.to"),
        clients
      ),
      Some("proj_dial")
    )

  test("other addresses listed for different projects decide nothing"):
    assertEquals(
      ClientProjects.projectFor("naftoligug@gmail.com", Seq("ygoldsmith@dialarebbi.com", "yehudah@lrbcol.org"), clients),
      None
    )

  test("a listed sender decides even when the other addresses disagree"):
    assertEquals(
      ClientProjects.projectFor("yehudah@lrbcol.org", Seq("ygoldsmith@dialarebbi.com"), clients),
      Some("proj_lrbcol")
    )

  test("a message with no listed address is for no project"):
    assertEquals(ClientProjects.projectFor("stranger@example.com", Seq("other@example.org"), clients), None)
