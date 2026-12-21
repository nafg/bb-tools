package agentmailcore

class EmailAddressTest extends munit.FunSuite:
  test("the display name is what comes before the address, without quotes"):
    assertEquals(EmailAddress.displayName("Pat Doe <pat@acme.example>"), Some("Pat Doe"))
    assertEquals(EmailAddress.displayName("\"Doe, Pat\" <pat@acme.example>"), Some("Doe, Pat"))
    assertEquals(EmailAddress.displayName("pat@acme.example"), None)
    assertEquals(EmailAddress.displayName("<pat@acme.example>"), None)

  test("a field is labelled by its display name, else its address"):
    assertEquals(EmailAddress.label("Pat Doe <pat@acme.example>"), "Pat Doe")
    assertEquals(EmailAddress.label("Pat@Acme.example"), "pat@acme.example")

  test("distinct keeps the first field of each address, ignoring case, and leaves out excluded addresses"):
    val fields = List(
      "Agent <agent@mail.example>",
      "Pat Doe <pat@acme.example>",
      "support@vendor.example",
      "PAT@acme.example",
      "not an address"
    )
    assertEquals(
      EmailAddress.distinct(fields, excluded = Set("agent@mail.example")),
      List("Pat Doe <pat@acme.example>", "support@vendor.example")
    )

  test("a typed list keeps display names whole, even with commas inside quotes"):
    assertEquals(
      EmailAddress.splitList("Pat Doe <pat@acme.example>, \"Doe, Robin\" <robin@acme.example>; support@vendor.example"),
      List("Pat Doe <pat@acme.example>", "\"Doe, Robin\" <robin@acme.example>", "support@vendor.example")
    )

  test("bare addresses in a typed list may be separated by spaces alone"):
    assertEquals(
      EmailAddress.splitList("pat@acme.example robin@acme.example,\n support@vendor.example ,"),
      List("pat@acme.example", "robin@acme.example", "support@vendor.example")
    )
