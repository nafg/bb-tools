package reviewbuild

import reviewcore.*

import java.nio.file.{Files, Path}

class SettingsFileTest extends munit.FunSuite:
  private val defaults =
    """releaseNotes = none
      |models { quick = [{ model = small, effort = low }], careful = [{ model = large, effort = low }] }
      |questions {
      |  one { about = commit, title = One, models = ${models.quick}, ask = "Is it one?" }
      |  two { about = tests, title = Two, models = ${models.quick}, ask = "Are they two?" }
      |  three { about = tests, title = Three, models = ${models.careful}, ask = "Are they three?" }
      |}
      |""".stripMargin

  private def settings(project: String): ProjectSettings = SettingsFile.read(defaults + project).fold(fail(_), identity)
  private def problem(project: String): String          = SettingsFile.read(defaults + project).fold(identity, s => fail(s"it was read as $s"))

  private val one = Question("one", Subject.Commit, "One", Vector(Model("small", "low")), "Is it one?")
  private val three = Question("three", Subject.Tests, "Three", Vector(Model("large", "low")), "Are they three?")

  test("a project changes only what it names"):
    val changed = settings("releaseNotes = trailers\nquestions.two.enabled = false\nquestions.one.models = ${models.careful}")
    assertEquals(changed, ProjectSettings(ReleaseNotes.Trailers, Vector(one.copy(models = Vector(Model("large", "low"))), three)))

  test("other models under a name go to every question that refers to it"):
    assertEquals(settings("models.quick = [{ model = other, effort = high }]").questions.filterNot(_ == three).map(_.models), Vector.fill(2)(Vector(Model("other", "high"))))

  test("a project's own question is asked too, without the indentation of its text"):
    val asked = settings("questions.its-own { about = message, title = Own, models = ${models.quick}, ask = \"\"\"\n    First.\n\n      - then\n  \"\"\" }").questions
    assertEquals(asked.find(_.name == "its-own").map(_.text), Some("First.\n\n  - then"))

  test("a question depends on the whole commit only if it says so"):
    assertEquals(settings("questions.three.dependsOnWholeCommit = true").questions, settings("").questions.map(q => if q == three then q.copy(dependsOnWholeCommit = true) else q))

  test("a misspelled name is refused with its line and the names there are"):
    val line = defaults.linesIterator.length + 1
    assertEquals(problem("questions.tow.enabled = false").contains(s"${ProjectSettings.FileName}: $line"), true)
    assert(problem("questions.tow.enabled = false").contains("one, three, two"))
    assert(problem("questions.one.enable = false").contains("\"enable\""))
    assert(problem("releaseNote = none").contains("releaseNote"))
    assert(problem("releaseNotes = trailer").contains("paragraph"))

  test("the defaults that come with the plugin can be read"):
    val text = Files.readString(Path.of("bb-plugin-review/review-defaults.conf"))
    assert(SettingsFile.read(text).exists(_.questions.nonEmpty), SettingsFile.read(text))
