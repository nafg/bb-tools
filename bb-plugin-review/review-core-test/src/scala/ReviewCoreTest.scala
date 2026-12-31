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
