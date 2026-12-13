package threadsummariescore

class ActivityTest extends munit.FunSuite:
  test("only the user's own messages are read back as theirs"):
    def rendered(from: Sender) = Activity.render(Activity.Message(1, 0, from, "Fix it"))
    assertEquals(Activity.userText(rendered(Sender.User)), Some("Fix it"))
    assertEquals(Activity.userText(rendered(Sender.Thread("thr_2"))), None)
    assertEquals(Activity.userText(rendered(Sender.Plugin("agentmail"))), None)

  test("who wrote a message is named"):
    assert(Activity.render(Activity.Message(1, 0, Sender.User, "fix it")).startsWith("USER:\nfix it"))
    assert(Activity.render(Activity.Message(1, 0, Sender.Thread("thr_a"), "x")).startsWith("MESSAGE FROM THREAD thr_a"))
    assert(Activity.render(Activity.Message(1, 0, Sender.Bb("child-completed"), "x")).startsWith("BB (child-completed)"))

  test("a command keeps its output only as evidence"):
    val plain = Activity.render(Activity.Done(1, 0, Work.Command("ls", None), nested = false))
    assertEquals(plain, "$ ls")
    val push = Activity.render(Activity.Done(1, 0, Work.Command("git push", Some("To github.com:a/b\n  main -> main")), nested = false))
    assert(push.contains("→ To github.com:a/b"))

  test("a subagent's work is set under the turn"):
    val text = Activity.render(Activity.Done(1, 0, Work.WebFetch("https://x"), nested = true))
    assert(text.startsWith("  ↳ [read] https://x"))

  test("long text is cut, saying how much was left out"):
    val text = Activity.render(Activity.Done(1, 0, Work.Reply("a" * 7000), nested = false))
    assert(text.endsWith("…[1000 more chars]"))
