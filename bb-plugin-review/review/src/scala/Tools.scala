package review

import reviewcore.{ExplanationInput, Relation}

import scala.util.Try

/** What agents are told about the two tools, and how their input is read. */
object Tools:
  val ListName   = "review_list_changes"
  val CommitName = "review_commit"

  val ListDescription =
    "Shows the changes staged in git as a numbered list, with the id review_commit needs. Stage the changes of exactly one commit first " +
      "(git add). Also shows the changes of a commit that already exists, to explain it."

  val CommitDescription =
    "Commits what review_list_changes showed, explained as a list of ideas. It writes the commit message from the explanation, and the " +
      "commit's review page shows each idea with its changes and your notes beside the lines. If something is wrong with the explanation, or " +
      "what is staged has changed, nothing is committed and it says why."

  val Instructions =
    s"Make commits with $CommitName, never with `git commit`: stage the changes of one commit with git, call $ListName, then $CommitName. " +
      "Use its amend option in place of `git commit --amend`. Rebasing with git is fine."

  private def obj(required: String*)(properties: (String, ujson.Value)*): ujson.Obj =
    ujson.Obj("type" -> "object", "properties" -> ujson.Obj.from(properties), "required" -> required.toList, "additionalProperties" -> false)

  private def typed(name: String, description: String) = ujson.Obj("type" -> name, "description" -> description)
  private def listOf(items: ujson.Value, description: String) = ujson.Obj("type" -> "array", "items" -> items, "description" -> description)

  val ListSchema: ujson.Value = obj()(
    "folder" -> typed("string", "The worktree to look in, as an absolute path. Only needed when it isn't the thread's own."),
    "amend"  -> typed("boolean", "Show what the last commit would contain after amending it with what is staged."),
    "commit" -> typed("string", "Show this existing commit instead of what is staged.")
  )

  val CommitSchema: ujson.Value = obj("id", "summary", "problem", "solution", "ideas", "beforeLanding", "releaseNotes")(
    "id"      -> typed("string", s"The changes id that $ListName gave."),
    "summary" -> typed("string", "The first line of the commit message: what the commit does, in at most 100 characters."),
    "problem" -> typed("string", "Why the commit is needed: what is wrong or missing without it, for a reader who doesn't know. Paragraphs are separated by blank lines."),
    "solution" -> typed("string", "What the commit does about it, as a whole, and why this way. Leave out what the ideas say. May be empty when they say it all."),
    "ideas" -> listOf(
      obj("title", "relation", "short", "changes")(
        "title" -> typed("string", "The idea in a few words."),
        "relation" -> ujson.Obj(
          "type"        -> "string",
          "enum"        -> Relation.values.toList.map(_.name),
          "description" -> "main: what the commit is for. needed-first: something the main change builds on. follows: something that has to change because of it."
        ),
        "short"   -> typed("string", "One sentence for the commit message saying what this idea changes and why. File names are added to it."),
        "changes" -> listOf(ujson.Obj("type" -> "integer"), "The numbers of the changes that make up the idea, in the order they are best read."),
        "notes" -> listOf(
          obj("change", "line", "text")(
            "change" -> typed("integer", "The number of the change the note is on."),
            "line"   -> typed("string", "Text copied from the line the note goes beside."),
            "text"   -> typed("string", "What a reviewer can't see from the code: why it is so, what was considered, what it relies on. `code` may be in backticks."),
            "look"   -> typed("boolean", "True for what the reviewer has to look at: a decision, a risk, a compromise.")
          ),
          "Remarks shown beside single lines, only where a reviewer would otherwise stop and wonder."
        )
      ),
      "Every change in the list, divided into the ideas a reviewer should take in one at a time, in reading order. Each change belongs to exactly one."
    ),
    "beforeLanding" -> typed("string", "What has to happen before this lands, or \"none\"."),
    "releaseNotes"  -> typed("string", "What users of the software will notice, or \"none\"."),
    "trailers"      -> listOf(ujson.Obj("type" -> "string"), "Lines for the end of the message, such as Co-Authored-By.")
  )

  final case class CommitRequest(id: String, explanation: ExplanationInput, trailers: Vector[String])

  def commitRequest(input: ujson.Value): CommitRequest =
    Try {
      val fields = input.obj
      // Some models send a nested structure as a string of JSON.
      fields.get("ideas").flatMap(_.strOpt).foreach(text => fields.put("ideas", ujson.read(text)))
      val id       = fields.remove("id").map(_.str).getOrElse(throw Refused(s"id is missing: $ListName gives it"))
      val trailers = fields.remove("trailers").fold(Vector.empty)(_.arr.map(_.str).toVector)
      CommitRequest(id, upickle.default.read[ExplanationInput](input), trailers)
    }.recover {
      case e: Refused => throw e
      case e          => throw Refused(s"the explanation can't be read: ${Option(e.getMessage).getOrElse(e)}")
    }.get
