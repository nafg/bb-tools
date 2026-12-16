package activitycore

class StarterTest extends munit.FunSuite:
  private val ordinary = TurnRequest("user", None, "", Set.empty, "please fix it", startsThread = false, None)

  test("the user's own message"):
    assertEquals(Starter.of(ordinary), Some(Starter.User))

  test("a thread the user spawned"):
    assertEquals(Starter.of(ordinary.copy(startsThread = true)), Some(Starter.User))

  test("a thread another thread spawned is started by its parent"):
    assertEquals(Starter.of(ordinary.copy(startsThread = true, parentThreadId = Some("p"))), Some(Starter.Threads(Set("p"))))

  test("a message from another thread"):
    val r = ordinary.copy(initiator = "agent", senderThreadId = Some("t"), text = "[bb message from thread:t]\n\nhi")
    assertEquals(Starter.of(r), Some(Starter.Threads(Set("t"))))

  test("a child's outcome is started by the child, found in the subject or the text"):
    val subject = ordinary.copy(initiator = "system", systemMessageKind = "child-completed", subjectThreadIds = Set("c"), text = "[bb system]")
    assertEquals(Starter.of(subject), Some(Starter.Threads(Set("c"))))
    val batch = ordinary.copy(initiator = "system", systemMessageKind = "child-outcome-batch", text = "[bb system]\n\n- @thread:thr_a1 completed.\n- @thread:thr_b2 completed.")
    assertEquals(Starter.of(batch), Some(Starter.Threads(Set("thr_a1", "thr_b2"))))

  test("automations, subscriptions and other bb notices are not the user's work"):
    assert(Starter.of(ordinary.copy(text = "[bb automation due:auto_x]")).isEmpty)
    assert(Starter.of(ordinary.copy(text = "[bb subscription #3] CI passed")).isEmpty)
    assert(Starter.of(ordinary.copy(initiator = "system", systemMessageKind = "ownership-assigned", text = "[bb system]")).isEmpty)
    assert(Starter.of(ordinary.copy(initiator = "system", text = "Please continue.")).isEmpty)

  test("a starter survives being kept as text"):
    val all = Seq(None, Some(Starter.User), Some(Starter.Threads(Set("b", "a"))))
    all.foreach(s => assertEquals(Starter.decode(Starter.encode(s)), s))

  test("a message is the user's unless another thread, bb, an automation or a plugin sent it"):
    assert(ordinary.isUserMessage)
    assert(!ordinary.copy(senderThreadId = Some("t")).isUserMessage)
    assert(!ordinary.copy(text = "[bb automation due:auto_x]").isUserMessage)
    assert(!ordinary.copy(originPluginId = Some("some-plugin")).isUserMessage)
    assert(!ordinary.copy(text = "BB plan-progress automatic reminder: several work calls have run.").isUserMessage)
    assert(!ordinary.copy(initiator = "system").isUserMessage)

  test("the request that starts one of bb's hidden workers is not the user's message"):
    assert(!ordinary.copy(startsThread = true, inHiddenThread = true).isUserMessage)

  test("the request that starts a thread an agent spawned is not the user's message"):
    assert(!ordinary.copy(startsThread = true, parentThreadId = Some("p"), spawnedByAgent = true).isUserMessage)

  test("the request that starts a child thread the user spawned is the user's message"):
    assert(ordinary.copy(startsThread = true, parentThreadId = Some("p")).isUserMessage)

  test("the request that starts a thread a plugin started by itself is not the user's message"):
    Seq("agentmail", "automations", "slopcop").foreach(plugin =>
      assert(!ordinary.copy(startsThread = true, threadOriginPluginId = Some(plugin)).isUserMessage, plugin)
    )

  test("the request that starts a thread a plugin started for the user is the user's message"):
    assert(ordinary.copy(startsThread = true, threadOriginPluginId = Some("converse")).isUserMessage)

  test("what the user writes later in a thread a plugin started is the user's message"):
    assert(ordinary.copy(threadOriginPluginId = Some("agentmail")).isUserMessage)

  test("what the user writes in a hidden side chat is the user's message"):
    assert(ordinary.copy(inHiddenThread = true).isUserMessage)

  test("a hidden thread's turns are not work the user set going"):
    assert(Starter.of(ordinary.copy(inHiddenThread = true)).isEmpty)
