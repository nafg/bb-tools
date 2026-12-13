package conversecore

import ReplyMove.*

class ReplyMoveTest extends munit.FunSuite:
  test("back starts the piece over once it has played a while"):
    assertEquals(target(Back, current = 3, pieces = 6, playedMs = Some(5000)), 3)

  test("back just after a piece starts, or between pieces, goes to the one before"):
    assertEquals(target(Back, current = 3, pieces = 6, playedMs = Some(500)), 2)
    assertEquals(target(Back, current = 3, pieces = 6, playedMs = None), 2)

  test("back from the first piece starts it over"):
    assertEquals(target(Back, current = 0, pieces = 6, playedMs = Some(100)), 0)

  test("forward goes to the next piece, and past the last ends the reply"):
    assertEquals(target(Forward, current = 3, pieces = 6, playedMs = Some(100)), 4)
    assertEquals(target(Forward, current = 5, pieces = 6, playedMs = Some(100)), 6)

  test("next reply ends this one wherever it is"):
    assertEquals(target(NextReply, current = 1, pieces = 6, playedMs = None), 6)
