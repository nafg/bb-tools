package localgitcore

import subscriptionsource.Catalog

class LocalBranchTest extends munit.FunSuite:
  private val bbTools = LocalBranch("/home/me/bb-tools", "master")

  test("reads /path#branch, including branch names with slashes, and round-trips"):
    assertEquals(LocalBranch.parse("/home/me/bb-tools#master"), Right(bbTools))
    assertEquals(LocalBranch.parse("/home/me/bb-tools/#bb/fix-x"), Right(LocalBranch("/home/me/bb-tools", "bb/fix-x")))
    assertEquals(LocalBranch.parse(bbTools.written), Right(bbTools))

  test("a relative path or a missing branch is refused, with how to write one"):
    assertEquals(LocalBranch.parse("relative/path#master"), Left("write a local branch as /absolute/path/to/repo#branch, not relative/path#master"))
    assert(LocalBranch.parse("/home/me/bb-tools").isLeft)

  test("a first check reports nothing; a move forward reports the new commits once"):
    assertEquals(LocalBranchWatch.check(bbTools, None, "aaa", None).events, Nil)
    assertEquals(LocalBranchWatch.check(bbTools, Some("aaa"), "aaa", None).events, Nil)
    val moved = LocalBranchWatch.check(bbTools, Some("aaaaaaaaaaaa"), "bbbbbbbbbbbb", Some(Movement(2, List("Second", "First"), rewritten = false)))
    assertEquals(moved.events.map(_.eventType), List(LocalGitTypes.forward))
    assertEquals(
      moved.events.map(_.text),
      List("master in /home/me/bb-tools moved from aaaaaaaaaa to bbbbbbbbbb. 2 new commits: Second; First.")
    )
    assert(!moved.finished)
    assertEquals(LocalBranchWatch.decode(moved.state), Right("bbbbbbbbbbbb"))

  test("a rewritten branch says so, and a move git couldn't describe is only a move"):
    val rewritten = LocalBranchWatch.check(bbTools, Some("aaaaaaaaaaaa"), "cccccccccccc", Some(Movement(1, List("Redo"), rewritten = true)))
    assertEquals(rewritten.events.map(_.eventType), List(LocalGitTypes.rewritten))
    assertEquals(
      rewritten.events.map(_.text),
      List("master in /home/me/bb-tools was rewritten from aaaaaaaaaa to cccccccccc. 1 new commit: Redo.")
    )
    assertEquals(LocalBranchWatch.check(bbTools, Some("aaa"), "ccc", None).events.map(_.eventType), List(LocalGitTypes.moved))

  test("the event types nest by name, and every event is of one of them"):
    assertEquals(LocalGitTypes.root.misnamed, Nil)
    val catalog = Catalog(List(LocalGitTypes.root))
    List(LocalGitTypes.moved, LocalGitTypes.forward, LocalGitTypes.rewritten).foreach(t => assert(catalog.get(t).isDefined, t))
