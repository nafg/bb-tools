package conversecore

class IdleOutcomeTest extends munit.FunSuite:
  // The 03:00 case: a second question steered in while the reply to the first
  // was being written; the turn ended, and the agent answered it in a new turn.
  test("a message of the user's after the agent's latest one is still unanswered"):
    assertEquals(IdleOutcome.of(latestReplySeq = Some(2914), latestUserMessageSeq = Some(2915)), IdleOutcome.Unanswered)

  test("a message of the user's with no reply in the thread at all is unanswered"):
    assertEquals(IdleOutcome.of(latestReplySeq = None, latestUserMessageSeq = Some(3)), IdleOutcome.Unanswered)

  test("a reply after the user's latest message answers it, steered in or not"):
    assertEquals(IdleOutcome.of(latestReplySeq = Some(2920), latestUserMessageSeq = Some(2915)), IdleOutcome.Answered)

  test("a thread with no message of the user's owes nothing"):
    assertEquals(IdleOutcome.of(latestReplySeq = Some(7), latestUserMessageSeq = None), IdleOutcome.Answered)
