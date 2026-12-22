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

  test("stretch lines are read one per stretch, and an answer missing one is refused"):
    val answer = "===LINE 1=== Fixed the\nsearch page.\n===LINE 2=== Planned the next release."
    assertEquals(Prompts.parseStretchLines(answer, 2), Right(Vector("Fixed the search page.", "Planned the next release.")))
    assert(Prompts.parseStretchLines(answer, 3).isLeft)
    assert(Prompts.parseStretchLines("===LINE 1===\n===LINE 2=== b", 2).isLeft)

  test("a stretch key is the window key billing uses"):
    val window = activitycore.Window("thr_1", "2026-10-19", 1000L, 2000L)
    assertEquals(StretchKey.parse(window.key), Right(StretchKey("thr_1", 1000L, 2000L)))
    assertEquals(StretchKey.parse(window.key).map(_.text), Right(window.key))
    assert(StretchKey.parse("thr_1|2000|1000").isLeft)

  test("a day's entries are read with the stretches each covers, one stretch alone keeping its line"):
    val lines = Vector("Found why labels misprinted.", "Added search.", "Fixed printing.")
    assertEquals(
      Prompts.parseDayEntries(
        "===DAY 2026-10-19===\n===ENTRY 1, 3===\nFound and\nfixed misprinted labels.\n===ENTRY 2===\n",
        Vector("2026-10-19" -> lines)
      ),
      Right(Map("2026-10-19" -> Vector(Vector(1, 3) -> "Found and fixed misprinted labels.", Vector(2) -> "Added search.")))
    )

  test("only the stretches of under a minute are marked so when a day's entries are asked for"):
    val prompt = Prompts.dayEntries(Vector("2026-10-19" -> Vector(WorkedStretch("Fixed it.", 60_000), WorkedStretch("Checked it.", 59_999))))
    assert(prompt.endsWith("Day 2026-10-19:\n  1. Fixed it.\n  2. (under a minute) Checked it."), prompt)

  test("entries that leave out or repeat a stretch, or whose notes are missing, are refused"):
    def day(entries: String) = Prompts.parseDayEntries(s"===DAY 2026-10-19===\n$entries", Vector("2026-10-19" -> Vector("a", "b")))
    assert(day("===ENTRY 1===\nFixed printing.").isLeft)
    assert(day("===ENTRY 1, 2===\nFixed printing.\n===ENTRY 2===\nAdded search.").isLeft)
    assert(day("").isLeft)
    assert(day("===ENTRY 1, 2===\n").isLeft)
    // Notes too long come whole: whoever asked has them shortened.
    assertEquals(day(s"===ENTRY 1, 2===\n${"x" * 501}").map(_("2026-10-19").map(_._2.length)), Right(Vector(501)))
    assert(Prompts.parseDayEntries("===ENTRY 1===\nFixed.", Vector("2026-10-19" -> Vector("a"))).isLeft)

  test("day notes are read by day, whatever order they come in"):
    val answer = "===DAY 2026-10-20===\nFixed\nprinting.\n===DAY 2026-10-19===\nAdded search."
    assertEquals(
      Prompts.parseDayNotes(answer, Vector("2026-10-19", "2026-10-20")),
      Right(Map("2026-10-19" -> "Added search.", "2026-10-20" -> "Fixed printing."))
    )
    assert(Prompts.parseDayNotes(answer, Vector("2026-10-21")).isLeft)
