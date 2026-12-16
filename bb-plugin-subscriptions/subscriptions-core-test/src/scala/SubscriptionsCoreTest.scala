package subscriptionscore

import subscriptionsource.*

class SubscriptionsCoreTest extends munit.FunSuite:
  private val threads = Catalog(List(ThreadTypes.root))

  test("a thread is written by its id, and its ending is reported once, with its last reply"):
    assertEquals(ThreadSubject.resolve("thr_abc123"), Resolution.Resolved("thr_abc123", "@thread:thr_abc123"))
    assertEquals(ThreadSubject.resolve(" @thread:thr_abc123 "), Resolution.Resolved("thr_abc123", "@thread:thr_abc123"))
    assert(ThreadSubject.resolve("bb:thread/thr_abc123/archived").isInstanceOf[Resolution.Invalid])
    assertEquals(ThreadWatch.check("thr_x1", None, ThreadLife.Open, "T", None).events, Nil)
    assertEquals(ThreadWatch.check("thr_x1", Some(ThreadLife.Open), ThreadLife.Open, "T", None).events, Nil)
    val archived = ThreadWatch.check("thr_x1", Some(ThreadLife.Open), ThreadLife.Archived, "Port to Slick 4", Some("Done; MR !44 merged."))
    assert(archived.finished)
    assertEquals(
      archived.events,
      List(
        Event(
          ThreadTypes.archived,
          "Thread \"Port to Slick 4\" (@thread:thr_x1) was archived.\nIts last reply:\n  Done; MR !44 merged.",
          Map("title" -> AttributeValue.One("Port to Slick 4"))
        )
      )
    )
    assertEquals(ThreadWatch.check("thr_x1", Some(ThreadLife.Open), ThreadLife.Deleted, "T", None).events.map(_.eventType), List(ThreadTypes.deleted))
    assertEquals(ThreadTypes.root.misnamed, Nil)
    assert(threads.validate(Selection(List(ThreadTypes.ended))).isRight)

  test("what is stored for a thread reads back, and a state stored before turns were watched reads as not watching them"):
    for state <- List(ThreadState(ThreadLife.Open, None), ThreadState(ThreadLife.Archived, Some(42))) do
      assertEquals(ThreadWatch.decode(ThreadWatch.encode(state)), Right(state))
    assertEquals(ThreadWatch.decode("thread Open"), Right(ThreadState(ThreadLife.Open, None)))

  test("a turn is the time from its start to its end; a start with no end yet is no turn"):
    import Turns.{Boundary, Turn, finished}
    def start(seq: Long) = Boundary(seq, at = seq * 10, ended = false)
    def end(seq: Long)   = Boundary(seq, at = seq * 10, ended = true)
    assertEquals(finished(List(start(1), end(2), start(3), end(4))), List(Turn(10, 20, 2), Turn(30, 40, 4)))
    assertEquals(finished(List(start(1), end(2), start(3))), List(Turn(10, 20, 2)))
    // A turn whose end never got recorded is followed by the next one's start.
    assertEquals(finished(List(start(1), start(3), end(4))), List(Turn(30, 40, 4)))

  test("a turn passes a filter that its files or commits exist only when it changed files or moved its branch"):
    val changedSomething = Selection(
      List(ThreadTypes.turnEnded),
      Map(ThreadTypes.turnEnded -> Filter.AnyOf(List(Filter.Exists(List("files")), Filter.Exists(List("commits")))))
    )
    val commit = BranchLog.Move(at = 0, commit = "0123456789abcdef", how = "commit: Add a thing")
    def turn(files: List[String], moves: List[BranchLog.Move]) =
      ThreadWatch.turnEnded("thr_x1", "T", "start", "end", List(FolderChanges("/repo", files, moves)))
    assert(changedSomething.delivers(turn(List("src/A.scala"), Nil)))
    assert(changedSomething.delivers(turn(Nil, List(commit))))
    assert(!changedSomething.delivers(turn(Nil, Nil)))
    assert(threads.validate(changedSomething).isRight)

  test("a turn of a thread that works in several folders tells what changed in each, under that folder"):
    val commit = BranchLog.Move(at = 0, commit = "0123456789abcdef", how = "commit: Add a thing")
    val event = ThreadWatch.turnEnded(
      "thr_x1",
      "T",
      "start",
      "end",
      List(FolderChanges("/one", List("src/A.scala"), Nil), FolderChanges("/two", List("src/B.scala"), List(commit)))
    )
    assert(event.text.contains("Changed in /one during it:\n  src/A.scala\nChanged in /two during it:\n  src/B.scala\n"))
    assert(event.text.endsWith("Its branch there moved:\n  0123456789 commit: Add a thing"))
    assertEquals(event.attributes("files"), AttributeValue.Many(List("src/A.scala", "src/B.scala")))

  test("a branch's moves are read from git's log of it, whatever spaces the committer's name has"):
    val log = List(
      "0000000000000000000000000000000000000000 1111111111111111111111111111111111111111 Ada M. Lovelace <ada@example.com> 1797160196 -0500\tbranch: Created from master",
      "not a reflog line",
      "1111111111111111111111111111111111111111 2222222222222222222222222222222222222222 Ada M. Lovelace <ada@example.com> 1797160235 +0000\tcommit (amend): Fix: the thing"
    ).mkString("\n")
    assertEquals(
      BranchLog.moves(log),
      List(
        BranchLog.Move(1797160196, "1111111111111111111111111111111111111111", "branch: Created from master"),
        BranchLog.Move(1797160235, "2222222222222222222222222222222222222222", "commit (amend): Fix: the thing")
      )
    )

  private val result = CheckResult("state", "o/r#1", "merged", "https://forge/o/r/pull/1", Nil, finished = false)
  private def item(text: String) = Event("forge.request.comment", text, heading = Some("New on o/r#1:"))

  test("a subscriber is told the events it selected but didn't cause, and events sharing a heading are listed under it"):
    val events = List(
      Event("forge.request.ci.passed", "CI passed."),
      item("- by alice"),
      Event("forge.request.merged", "Merged."),
      item("- by bob").copy(byThread = Some("thr_me")),
      item("- by carol")
    )
    val delivered = Report.delivered(Selection(List("forge.request.comment", "forge.request.merged")), "thr_me", events)
    assertEquals(delivered.map(_.text), List("- by alice", "Merged.", "- by carol"))
    assertEquals(
      Report.message(7, recovered = false, result, delivered, prompt = None),
      Some("[bb subscription #7] New on o/r#1:\n- by alice\n- by carol\nMerged.\nhttps://forge/o/r/pull/1")
    )
    val many = Report.lines((1 to 12).map(i => item(s"- $i")).toList, result.link)
    assertEquals(many.takeRight(2), List("- 10", "…and 2 more on https://forge/o/r/pull/1"))

  test("the prompt comes with events, and not with news of checking or of the subscription ending alone"):
    val event = Event("forge.request.merged", "Merged.")
    assertEquals(Report.message(7, recovered = false, result, Nil, Some("Wrap up.")), None)
    assertEquals(
      Report.message(7, recovered = true, result, List(event), Some("Wrap up.")),
      Some("[bb subscription #7] Checking o/r#1 works again.\nMerged.\nhttps://forge/o/r/pull/1\n\nWrap up.")
    )
    assertEquals(
      Report.message(7, recovered = false, result.copy(finished = true), Nil, Some("Wrap up.")),
      Some("[bb subscription #7] This subscription has ended: o/r#1 is now merged.\nhttps://forge/o/r/pull/1")
    )

  test("a new subscriber is told what it will hear of, from the descriptions of the types it named, and when it ends"):
    val kind = threads.get(ThreadTypes.thread).get
    assertEquals(
      Describe.promise(threads, kind, Selection(List(ThreadTypes.archived))),
      "This thread will get a message when it is archived. The subscription ends when it is archived or deleted."
    )
    val filtered = Selection(List(ThreadTypes.ended), Map(ThreadTypes.thread -> Filter.Prefix(Map("title" -> "Port"))))
    assertEquals(
      Describe.promise(threads, kind, filtered),
      "This thread will get a message when it is archived or deleted, with its last reply. Of bb.thread events, only " +
        "those that pass the filter given for it are sent. The subscription ends when it is archived or deleted."
    )
    assertEquals(
      Describe.eventTypes(List(ThreadTypes.root)).linesIterator.take(4).toList,
      List(
        "bb: bb itself",
        "  bb.thread: it finishes a turn, or is archived or deleted",
        "    Subject: the thread's id (thr_…). Ends when it is archived or deleted.",
        "    Attributes: title (the thread's title)."
      )
    )

  test("table padding and inline HTML are dropped from quoted text"):
    val table = List(
      "| Incompatibility | Symbol      | Problem                                      |",
      "|-----------------|-------------|----------------------------------------------|",
      "| Source          | `a.b.c`     | <strong>DirectMissingMethodProblem</strong><p><small>gone</small></p> |",
      "  indented   code"
    ).mkString("\n")
    assertEquals(
      Text.visibleText(table),
      List(
        "| Incompatibility | Symbol | Problem |",
        "|---|---|---|",
        "| Source | `a.b.c` | DirectMissingMethodProblem gone |",
        "  indented code"
      ).mkString("\n")
    )

  test("hidden HTML comments and runs of blank lines are dropped from quoted text"):
    assertEquals(
      Text.visibleText("<!-- marker -->\n\n**Use 2.7.0.**\n\n\n\n<details>\n<!-- a\nb -->x  \n</details>\n"),
      "**Use 2.7.0.**\n\n<details>\nx\n</details>"
    )

