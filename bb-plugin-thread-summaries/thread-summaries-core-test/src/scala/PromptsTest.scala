package threadsummariescore

class PromptsTest extends munit.FunSuite:
  test("a session answer is read in two parts"):
    val answer = "===SUMMARY===\nDid things.\n===BRIEF===\nThe thread is for X."
    assertEquals(Prompts.parseSession(answer), Right(SessionOutput("Did things.", "The thread is for X.")))

  test("an answer without the markers is refused, not guessed at"):
    assert(Prompts.parseSession("Did things.").isLeft)
    assert(Prompts.parseSession("===BRIEF===\nb\n===SUMMARY===\ns").isLeft)
    assert(Prompts.parseBrief("no marker").isLeft)

  test("parts keep blocks whole and in order, and never pass the limit"):
    val parts = Prompts.parts(Vector("aaaa", "bbbb", "cccc", "d" * 30), maxChars = 10)
    assertEquals(parts.take(2), Vector("aaaa\nbbbb", "cccc"))
    assert(parts.forall(_.length <= 10))
