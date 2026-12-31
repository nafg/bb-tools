package reviewcore

class ReviewCoreTest extends munit.FunSuite:
  private val patch =
    """diff --git a/src/A.scala b/src/A.scala
      |index 1..2 100644
      |--- a/src/A.scala
      |+++ b/src/A.scala
      |@@ -1,8 +1,9 @@ object A
      | package a
      |-val old = 1
      |+val now = 1
      |+val more = 2
      | 
      | def f = 1
      |-def g = 2
      |+def g = 3
      | def h = 4
      | --- not a header
      |@@ -40,3 +41,3 @@ class Far
      | x
      |--- removed sql comment
      |++++ added
      | y
      |diff --git a/run b/run
      |old mode 100644
      |new mode 100755
      |diff --git "a/caf\303\251.txt" "b/caf\303\251.txt"
      |new file mode 100644
      |index 0..1
      |--- /dev/null
      |+++ "b/caf\303\251.txt"
      |@@ -0,0 +1 @@
      |+hello
      |\ No newline at end of file
      |diff --git a/old name.txt b/new name.txt
      |similarity index 100%
      |rename from old name.txt
      |rename to new name.txt
      |""".stripMargin

  private val files  = Diff.parse(patch)
  private val pieces = Pieces.of(files)

  private def input(ideas: IdeaInput*) = ExplanationInput("Rename it", "It was old.", "It is new.", ideas.toVector, "none", "None.")
  private def idea(title: String, changes: Int*) = IdeaInput(title, Relation.Main, s"$title changes", changes.toVector)

  test("a patch is read with its paths, facts and line numbers"):
    assertEquals(files.map(f => f.path -> f.facts), Vector(
      "src/A.scala"  -> Vector.empty,
      "run"          -> Vector("mode changed to 100755"),
      "café.txt"     -> Vector("new file"),
      "new name.txt" -> Vector("renamed from old name.txt")
    ))
    assertEquals(files.head.hunks(1).rows, Vector(
      Row(RowKind.Same, Some(40), Some(41), "x"),
      Row(RowKind.Removed, Some(41), None, "-- removed sql comment"),
      Row(RowKind.Added, None, Some(42), "+++ added"),
      Row(RowKind.Same, Some(42), Some(43), "y")
    ))

  test("each run of changed lines is a piece, and so is a change that isn't lines"):
    assertEquals(
      pieces.map(p => (p.number, p.path, p.rows.length)),
      Vector((1, "src/A.scala", 3), (2, "src/A.scala", 2), (3, "src/A.scala", 2), (4, "run", 0), (5, "café.txt", 1), (6, "new name.txt", 0))
    )

  test("a piece keeps its key when other changes move it"):
    val moved = Diff.parse(patch.replace("-val old = 1\n", "").replace("@@ -40,3 +41,3 @@", "@@ -90,3 +95,3 @@"))
    assertEquals(Pieces.of(moved)(2).key, pieces(2).key)
    assertNotEquals(Pieces.of(moved)(0).key, pieces(0).key)

  test("equal changes in one file have different keys"):
    val twice = Diff.parse("diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1,1 +1,3 @@\n+a\n b\n+a\n")
    assertEquals(Pieces.of(twice).map(_.key).distinct.length, 2)

  test("a long new file is cut at blank lines, and nothing is lost"):
    val lines = Vector.tabulate(10)(d => Vector.tabulate(9)(l => s"def f${d}_$l") :+ "").flatten
    val added = Diff.parse(s"diff --git a/n b/n\nnew file mode 100644\n--- /dev/null\n+++ b/n\n@@ -0,0 +1,100 @@\n${lines.map("+" + _).mkString("\n")}\n")
    val parts = Pieces.of(added)
    assert(parts.length > 1)
    assert(parts.tail.forall(_.rows.head.text.endsWith("_0")))
    assertEquals(parts.flatMap(_.rows.map(_.text)), lines)

  test("an explanation has to place every change once"):
    val problems = ExplanationInput.resolve(input(idea("one", 1, 2, 9), idea("two", 2, 3, 4)), pieces).left.toOption.get
    assert(problems.contains("there is no change 9"))
    assert(problems.contains("these changes are in more than one place: 2"))
    assert(problems.contains("these changes are in no idea: 5, 6"))

  test("a note has to quote a line of its change"):
    val noted = idea("all", 1, 2, 3, 4, 5, 6).copy(notes = Vector(NoteInput(1, "def g", "wrong place")))
    val problem = ExplanationInput.resolve(input(noted), pieces).left.toOption.get.head
    assert(problem.contains("no line of change 1 contains, but change "), problem)

  test("the message has the parts, a map with file names, and nothing for none"):
    val explanation = ExplanationInput.resolve(input(idea("A", 1, 2, 3), idea("Rest", 4, 5, 6)), pieces).toOption.get
    assertEquals(
      Message.of(explanation, pieces, Vector("Co-Authored-By: X <x@example.com>")),
      """Rename it
        |
        |It was old.
        |
        |It is new.
        |
        |- A changes (A.scala).
        |- Rest changes (run, café.txt, new name.txt).
        |
        |Co-Authored-By: X <x@example.com>
        |""".stripMargin
    )

  test("a message's lines are wrapped"):
    val long        = Vector.fill(40)("word").mkString(" ")
    val explanation = Explanation("S", long, "", Vector(Idea("i", Relation.Main, long, pieces.map(_.key), Vector.empty)), None, None)
    val message     = Message.of(explanation, pieces, Vector.empty)
    assert(message.linesIterator.forall(_.length <= 72), message)
    assertEquals(message.split("\\s+").count(_ == "word"), 80)

  test("blocks show another idea's lines as context, and split where pieces are far apart"):
    val blocks = Blocks.of(files, pieces.filter(p => p.number == 1 || p.number == 3))
    assertEquals(blocks.length, 2)
    assertEquals(blocks.head.rows.filterNot(_.mine).map(_.row.text), Vector("def g = 2", "def g = 3"))

  test("a page has every change even when the explanation leaves some out"):
    val partial = Explanation("S", "", "", Vector(Idea("i", Relation.Main, "s", Vector(pieces(0).key), Vector.empty)), None, None)
    val page    = CommitPage.of(files, Some(partial))
    assertEquals(page.ideas.flatMap(_.blocks.flatMap(_.pieces)).toSet, pieces.map(_.key).toSet)
    assert(!CommitPage.fits(partial, pieces))

  /** The explanation of the patch, with a note on `def g` and one on `val more`. */
  private val explained =
    val noted = idea("Values", 1).copy(notes = Vector(NoteInput(1, "val more", "why more")))
    val other = idea("Rest", 2, 3, 4, 5, 6).copy(notes = Vector(NoteInput(2, "def g = 3", "why 3")))
    ExplanationInput.resolve(input(noted, other), pieces).toOption.get

  test("an explanation carries over to a changed commit, with its notes where their lines still are"):
    val now     = Pieces.of(Diff.parse(patch.replace("+val now = 1\n", "+val now = 10\n").replace("+def g = 3", "+def g = 4").replace("+hello", "+entirely different")))
    val carried = ExplanationUpdate.carry(explained, pieces, now)
    assertEquals(carried.explanation.ideas.map(i => i.title -> i.changes), Vector("Values" -> Vector(1), "Rest" -> Vector(2, 3, 4, 6)))
    assertEquals(carried.explanation.ideas.flatMap(_.notes).map(_.line), Vector("val more"))
    assertEquals(carried.lostNotes.map(_.line), Vector("def g = 3"))

  test("an update changes only what it names, and moves changes between ideas"):
    val before = ExplanationUpdate.carry(explained, pieces, pieces).explanation
    val update = ExplanationUpdate(
      problem = Some("It was wrong."),
      ideas = Vector(IdeaUpdate("Values", changes = Vector(2)), IdeaUpdate("Files", relation = Some(Relation.Follows), short = Some("Files"), changes = Vector(5))),
      order = Vector("Files")
    )
    val after = ExplanationUpdate(before, update).toOption.get
    assertEquals(after.copy(ideas = before.ideas), before.copy(problem = "It was wrong."))
    assertEquals(after.ideas.map(i => (i.title, i.changes, i.notes.map(_.line))), Vector(
      ("Files", Vector(5), Vector.empty),
      ("Values", Vector(1, 2), Vector("val more")),
      ("Rest", Vector(3, 4, 6), Vector.empty)
    ))

  test("an update that names an idea that isn't there is refused"):
    val before = ExplanationUpdate.carry(explained, pieces, pieces).explanation
    val update = ExplanationUpdate(ideas = Vector(IdeaUpdate("Valuse", short = Some("x"))), dropIdeas = Vector("None such"))
    assertEquals(ExplanationUpdate(before, update).left.toOption.map(_.length), Some(2))

  // Checks

  private def added(path: String, lines: String*) =
    FileDiff(path, Vector("new file"), Vector(Hunk("", lines.zipWithIndex.map((l, i) => Row(RowKind.Added, None, Some(i + 1), l)).toVector)))

  test("release notes are only taken where the project has them"):
    def refused(notes: ReleaseNotes) = List("", "None.", "A new button").filter(notes.problemWith(_).isDefined)
    assertEquals(refused(ReleaseNotes.Nowhere), List("A new button"))
    assertEquals(refused(ReleaseNotes.Trailers), List("A new button"))
    assertEquals(refused(ReleaseNotes.Paragraph), List(""))

  test("a question is asked about what the diff adds of its kind"):
    val code = added("src/A.scala", "/** One", "  * comment. */", "final case class A(x: Int):", "  private val top = 1", "  def f =", "    val local = 2 // why", "    local * 3")
    assertEquals(Item.of(Subject.Definitions, Vector(code)).map(_.line), Vector(3, 4, 5))
    assertEquals(Item.of(Subject.Comments, Vector(code)).map(_.line), Vector(1, 6))
    assertEquals(Item.of(Subject.Tests, Vector(code, added("a-test/src/B.scala", "class B"))).map(_.path), Vector("a-test/src/B.scala"))
    val onProse = Candidate("Subject", Vector(added("README.md", "class of its own", "# test")))
    assertEquals(onProse.applicable(Subject.values.toVector.map(s => Question(s.name, s, "", Vector.empty, ""))).map(_.subject), Vector(Subject.Commit, Subject.Message))

  test("an answer holds until what it is about changes"):
    val question = Question("K1", Subject.Comments, "Needed?", Vector(Model("haiku", "low")), "Is it?")
    val message  = Question("M1", Subject.Message, "Clear?", Vector(Model("haiku", "low")), "Is it?")
    val before   = Candidate("Subject", Vector(added("A.scala", "// why", "x"), added("B.scala", "y")))
    val otherFile = before.copy(files = Vector(before.files.head, added("B.scala", "z")))
    val reworded  = before.copy(message = "Other")
    assertEquals(otherFile.key(question), before.key(question))
    val dependent = question.copy(dependsOnWholeCommit = true)
    assertNotEquals(otherFile.key(dependent), before.key(dependent))
    assertNotEquals(before.copy(files = Vector(added("A.scala", "// because", "x"))).key(question), before.key(question))
    assertEquals(reworded.key(question), before.key(question))
    assertNotEquals(reworded.key(message), before.key(message))
    assertNotEquals(before.key(question.copy(text = "Is it really?")), before.key(question))

  test("a branch counts as changed when a commit is reworded, amended or moved, and not when it is only rebased"):
    val (first, second) = (Candidate("One", Vector(added("A.scala", "x"))), Candidate("Two", Vector(added("B.scala", "y"))))
    def fingerprints(commits: Candidate*) = Series(commits.zipWithIndex.map((c, i) => s"$i" -> c).toVector).fingerprints
    val before  = fingerprints(first, second)
    val rebased = second.copy(files = second.files.map(f => f.copy(hunks = f.hunks.map(h => h.copy(rows = h.rows.map(r => r.copy(now = r.now.map(_ + 10))))))))
    assertEquals(Series(Vector("other id" -> first, "another" -> rebased)).fingerprints, before)
    val changed = List(fingerprints(first.copy(message = "Won"), second), fingerprints(first, second.copy(files = Vector(added("B.scala", "z")))), fingerprints(second, first), fingerprints(first))
    assert(!changed.contains(before))
