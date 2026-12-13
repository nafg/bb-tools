package subscriptionsource

import AttributeValue.{Many, One}

class SelectionTest extends munit.FunSuite:
  private val comment = EventType(
    "forge.request.comment",
    "someone comments on it",
    attributes = List(Attribute("author", "who wrote it"), Attribute("body", "what it says")),
    children = List(EventType("forge.request.comment.inline", "someone comments on a line", attributes = List(Attribute("path", "the file"))))
  )
  private val catalog = Catalog(
    List(
      EventType(
        "forge",
        "a forge",
        children = List(
          EventType(
            "forge.request",
            "anything happens to it",
            subject = Some(SubjectKind("its URL", endsWhen = Some("it is merged"))),
            children = List(EventType("forge.request.merged", "it is merged"), comment)
          ),
          EventType("forge.branch", "it moves", subject = Some(SubjectKind("its URL")), children = List(EventType("forge.branch.pushed", "it moves")))
        )
      )
    )
  )

  private def event(eventType: String, attributes: (String, AttributeValue)*) = Event(eventType, "text", attributes.toMap)
  private def filter(json: String) = Filter.fromJson(ujson.read(json)).fold(e => fail(e), identity)

  test("filters test attributes in each dialect; a list passes when one value does, and a missing attribute fails"):
    val attributes = Map("author" -> One("alice"), "files" -> Many(List("src/A.scala", "docs/b.md")))
    assert(filter("""{"exact": {"author": "alice"}}""").matches(attributes))
    assert(!filter("""{"exact": {"author": "Alice"}}""").matches(attributes))
    assert(filter("""{"prefix": {"files": "docs/"}}""").matches(attributes))
    assert(filter("""{"suffix": {"files": ".scala"}}""").matches(attributes))
    assert(filter("""{"contains": {"author": "lic"}}""").matches(attributes))
    assert(!filter("""{"exact": {"author": "alice", "files": "x"}}""").matches(attributes))
    assert(!filter("""{"exact": {"missing": "x"}}""").matches(attributes))
    assert(filter("""{"not": {"exact": {"missing": "x"}}}""").matches(attributes))
    assert(filter("""{"any": [{"exact": {"author": "bob"}}, {"prefix": {"files": "src/"}}]}""").matches(attributes))
    assert(!filter("""{"all": [{"exact": {"author": "alice"}}, {"prefix": {"files": "test/"}}]}""").matches(attributes))
    assert(filter("""{"exists": ["author", "files"]}""").matches(attributes))
    assert(!filter("""{"exists": ["files"]}""").matches(Map("files" -> Many(Nil))))
    assert(!filter("""{"exists": ["missing"]}""").matches(attributes))

  test("filters are JSON objects with one dialect, and a malformed one is refused with what is wrong"):
    val written = """{"all":[{"exact":{"author":"alice"}},{"not":{"contains":{"body":"wip"}}},{"exists":["files"]}]}"""
    assertEquals(Filter.toJson(filter(written)).render(), written)
    assertEquals(filter(written).attributeNames, Set("author", "body", "files"))
    def refused(json: String) = Filter.fromJson(ujson.read(json)).left.toOption.getOrElse(fail(s"accepted $json"))
    assert(refused("""{"like": {"body": "x"}}""").startsWith("like is not a filter dialect"))
    assert(refused("""{"exact": {"a": "x"}, "not": {"exact": {"a": "y"}}}""").startsWith("a filter is an object with one key"))
    assert(refused("""{"exact": {"count": 3}}""").startsWith("exact takes an object from attribute names to strings"))
    assert(refused("""{"any": []}""").startsWith("any takes a non-empty array"))
    assertEquals(
      Filter.byType(ujson.read("""{"forge.request.comment": {"prefix": "x"}}""")).left.toOption.map(_.takeWhile(_ != ',')),
      Some("the filter on forge.request.comment: prefix takes an object from attribute names to strings")
    )

  test("a subscription delivers its types and the types below them, and a filter narrows only its own type and below"):
    val selection = Selection(
      List("forge.request"),
      Map("forge.request.comment" -> filter("""{"exact": {"author": "alice"}}"""))
    )
    assert(selection.delivers(event("forge.request.merged")))
    assert(selection.delivers(event("forge.request.comment.inline", "author" -> One("alice"))))
    assert(!selection.delivers(event("forge.request.comment", "author" -> One("bob"))))
    assert(!selection.delivers(event("forge.branch.pushed")))
    assert(!Selection(List("forge.request.comment")).delivers(event("forge.request")))
    val narrowed = Selection(List("forge.request.comment"), Map("forge.request" -> filter("""{"exact": {"author": "bob"}}""")))
    assert(narrowed.delivers(event("forge.request.comment", "author" -> One("bob"))))
    assert(!narrowed.delivers(event("forge.request.comment", "author" -> One("alice"))))

  test("types another type covers are dropped when a selection is normalized"):
    assertEquals(
      Selection(List("forge.request.merged", "forge.request.comment.inline", "forge.request.comment", "forge.request.merged")).normalized.types,
      List("forge.request.comment", "forge.request.merged")
    )

  test("the catalog accepts types of one kind of subject and filters that can apply, and says what is wrong otherwise"):
    def kind(types: List[String], filters: (String, String)*) =
      catalog.validate(Selection(types, filters.toMap.view.mapValues(filter).toMap)).map(_.name)
    assertEquals(kind(List("forge.request.merged", "forge.request.comment")), Right("forge.request"))
    assertEquals(kind(List("forge.branch")), Right("forge.branch"))
    assertEquals(kind(List("forge.request"), "forge.request.comment.inline" -> """{"prefix": {"path": "src/"}}"""), Right("forge.request"))
    assertEquals(kind(Nil), Left("name at least one event type"))
    assertEquals(
      kind(List("forge.request.closed")),
      Left("there is no event type forge.request.closed; the types below forge.request are forge.request.merged, forge.request.comment")
    )
    assertEquals(kind(List("other.thing")), Left("there is no event type other.thing; the installed sources' types start with forge"))
    assertEquals(
      kind(List("forge")),
      Left("forge is too general: it spans several kinds of subject (forge.request, forge.branch); name one of them or a type below it")
    )
    assertEquals(
      kind(List("forge.request.merged", "forge.branch.pushed")),
      Left("the types name different kinds of subject (forge.request, forge.branch); a subscription has one subject")
    )
    assertEquals(
      kind(List("forge.request.merged"), "forge.request.comment" -> """{"exact": {"author": "alice"}}"""),
      Left("the filter on forge.request.comment would never apply: no type subscribed to is forge.request.comment, above it or below it")
    )
    assertEquals(
      kind(List("forge.request"), "forge.request.comment" -> """{"prefix": {"path": "src/"}}"""),
      Left("the filter on forge.request.comment tests path, which not every forge.request.comment event carries; it can test author, body")
    )

  test("events and event types cross between plugins as JSON, with a type and string or list attributes"):
    import upickle.default.{read, write}
    val e = Event("forge.request.comment", "text", Map("author" -> One("alice"), "files" -> Many(List("a", "b"))), byThread = Some("thr_1"))
    assertEquals(write(e), """{"type":"forge.request.comment","text":"text","attributes":{"author":"alice","files":["a","b"]},"byThread":"thr_1"}""")
    assertEquals(read[Event](write(e)), e)
    assertEquals(read[List[EventType]](write(catalog.roots)), catalog.roots)
