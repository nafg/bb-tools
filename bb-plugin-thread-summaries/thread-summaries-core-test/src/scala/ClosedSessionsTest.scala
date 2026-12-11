package threadsummariescore

import activitycore.Session

class ClosedSessionsTest extends munit.FunSuite:
  private def session(start: Long, end: Long) = Session(start, end, Set("a"))
  private val (first, second)                 = (session(100, 200), session(500, 600))
  private val start                           = ClosedSessions(finishedThrough = 50, writtenAtClose = None)

  test("a session is written once the gap has passed since its end, and then not again while it is the latest"):
    assertEquals(start.next(Vector(first), now = 299, gapMs = 100), None)
    assertEquals(start.next(Vector(first), now = 300, gapMs = 100), Some(first))
    assertEquals(start.written(first, Vector(first)).next(Vector(first), now = 900, gapMs = 100), None)

  test("a session written at its close is written again when the next one begins, and that finishes it"):
    val both     = Vector(first, second)
    val finished = start.written(first, Vector(first)).written(first, both)
    assertEquals(start.written(first, Vector(first)).next(both, now = 510, gapMs = 100), Some(first))
    assertEquals(finished.next(both, now = 510, gapMs = 100), None)
    assertEquals(finished.next(both, now = 700, gapMs = 100), Some(second))

  test("a session that started before the writing began is left alone"):
    assertEquals(start.next(Vector(session(50, 60)), now = 900, gapMs = 100), None)
