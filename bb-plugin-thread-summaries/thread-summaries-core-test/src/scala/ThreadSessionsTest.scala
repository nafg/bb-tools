package threadsummariescore

import activitycore.Session

class ThreadSessionsTest extends munit.FunSuite:
  private val sessions = Vector(Session(100, 200, Set("a")), Session(500, 600, Set("a")))
  private def at(t: Long) = Activity.Message(t, t, Sender.User, "")

  test("an entry after a session ended still belongs to it until the next begins"):
    assertEquals(ThreadSessions.owner(sessions, 300), Some(sessions(0)))
    assertEquals(ThreadSessions.owner(sessions, 500), Some(sessions(1)))

  test("nothing owns an entry before the first session"):
    assertEquals(ThreadSessions.owner(sessions, 50), None)

  test("a session's entries run to the next session's start; the latest's run on"):
    val entries = Vector(at(50), at(150), at(450), at(500), at(9000))
    assertEquals(ThreadSessions.entriesOf(sessions, sessions(0), entries).map(_.at), Vector(150L, 450L))
    assertEquals(ThreadSessions.entriesOf(sessions, sessions(1), entries).map(_.at), Vector(500L, 9000L))
