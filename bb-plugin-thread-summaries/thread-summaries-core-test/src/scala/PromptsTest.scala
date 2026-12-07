package threadsummariescore

class PromptsTest extends munit.FunSuite:
  test("a session answer is read in two parts"):
    val answer = "===SUMMARY===\nDid things.\n===BRIEF===\nThe thread is for X."
    assertEquals(Prompts.parseSession(answer), Right(SessionOutput("Did things.", "The thread is for X.")))

  test("an answer without the markers is refused, not guessed at"):
    assert(Prompts.parseSession("Did things.").isLeft)
    assert(Prompts.parseSession("===BRIEF===\nb\n===SUMMARY===\ns").isLeft)
    assert(Prompts.parseBrief("no marker").isLeft)

  test("parts keep blocks whole and in order, carry their last block's key, and never pass the limit"):
    val parts = Prompts.parts(Vector(1 -> "aaaa", 2 -> "bbbb", 3 -> "cccc", 4 -> "d" * 30), maxChars = 10)
    assertEquals(parts.take(2), Vector(2 -> "aaaa\nbbbb", 3 -> "cccc"))
    assert(parts.forall(_._2.length <= 10))

  test("a session read in parts says which part this is, and a whole one says nothing about parts"):
    def prompt(part: Int, parts: Int) =
      Prompts.session(ThreadContext("thr_1", "Title", "project", None), None, "Mon to Tue", "transcript", part, parts)
    assert(prompt(2, 3).contains("(Mon to Tue).\n(This is part 2 of 3 of this session"), prompt(2, 3))
    assert(prompt(1, 1).contains("(Mon to Tue).\n\nWrite two things."), prompt(1, 1))
