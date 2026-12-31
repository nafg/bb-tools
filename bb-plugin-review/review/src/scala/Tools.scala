package review

import reviewcore.{ExplanationInput, ExplanationUpdate, Relation}

import scala.util.Try

/** What agents are told about the tools, and how their input is read. */
object Tools:
  val ListName   = "review_list_changes"
  val CommitName = "review_commit"
  val AmendName  = "review_amend"
  val LandName   = "review_land"
  val ConcernName = "review_concern"

  val ListDescription =
    "Shows the changes staged in git as a numbered list, with the id review_commit needs. Stage the changes of exactly one commit first " +
      "(git add). With amend, shows a commit that already exists, with what is staged folded in and its explanation, for review_amend."

  val CommitDescription =
    "Commits what review_list_changes showed, explained as a list of ideas. It writes the commit message from the explanation, and the " +
      "commit's review page shows each idea with its changes and your notes beside the lines. Other models check the commit first, which " +
      "takes a minute or two. If they find something, or something is wrong with the explanation, nothing is committed and it says why."

  val AmendDescription =
    "Changes a commit of the branch, the last or an older one, or tries a new one again that review_commit refused: folds in what was staged when review_list_changes listed it with amend, and " +
      "changes only those parts of its explanation that you give. Ideas and notes that still apply stay. The commit message follows the " +
      "explanation. The files in the worktree aren't touched. Every change has to be in an idea at the end; the list says which aren't yet."

  val ConcernDescription =
    "Writes a concern with a commit on the review page, beside the code it is about, where the user sees it appear. When the user tells you " +
      "one, call this as soon as they have said it, before you act on it, in their words without the filler. With own, it is a concern of yours: a doubt or " +
      "a decision in the code that you need the user's answer to."

  val LandDescription =
    "Moves the branch that this one goes to, such as master, forward over this branch's commits, from the first one on, as far as the user has " +
      "approved all of each on the review page. Only when the user asks to land, integrate or merge what they have reviewed. It pushes nothing, and " +
      "refuses if the branch has to be rebased first or a commit doesn't compile."

  val Instructions =
    s"Make commits with $CommitName, never with `git commit`: stage the changes of one commit with git, call $ListName, then $CommitName. " +
      s"To change a commit on the branch, or anything its message or review page says, stage the fix if there is one, call $ListName with " +
      s"amend, then $AmendName. Rebasing with git to reorder, drop or bring up to date is fine."

  private def obj(required: String*)(properties: (String, ujson.Value)*): ujson.Obj =
    ujson.Obj("type" -> "object", "properties" -> ujson.Obj.from(properties), "required" -> required.toList, "additionalProperties" -> false)

  private def typed(name: String, description: String) = ujson.Obj("type" -> name, "description" -> description)
  private def listOf(items: ujson.Value, description: String) = ujson.Obj("type" -> "array", "items" -> items, "description" -> description)

  val ListSchema: ujson.Value = obj()(
    "folder" -> typed("string", "The worktree to look in, as an absolute path. Only needed when it isn't the thread's own."),
    "amend"  -> typed("string", "HEAD or another commit of the branch: show it with what is staged, if anything, folded in."),
    "commit" -> typed("string", "Show this existing commit as it is, whatever is staged. Only to explain one that has no explanation.")
  )

  val ConcernSchema: ujson.Value = obj("commit", "text")(
    "commit" -> typed("string", "The commit it is about."),
    "path"   -> typed("string", "The file it is about, from the repository's top folder. Leave it out if it is about the commit as a whole."),
    "line"   -> typed("integer", "A line of that file it is about, counted in the file as the commit leaves it. Needed when the commit changes the file in several places."),
    "text"   -> typed("string", "The concern. For one of your own: what the user has to decide, what speaks for each way, and what you would do."),
    "own"    -> typed("boolean", "True when it is your concern, not the user's."),
    "folder" -> typed("string", "The worktree of the commit, as an absolute path. Only needed when it isn't the thread's own.")
  )

  val LandSchema: ujson.Value = obj()(
    "folder"   -> typed("string", "The worktree of the branch, as an absolute path. Only needed when it isn't the thread's own."),
    "check"    -> typed("boolean", "True to only see what would land, and what has to happen first."),
    "prepared" -> typed("boolean", "True once everything that the commits say has to happen before they land has happened.")
  )

  private val note = obj("change", "line", "text")(
    "change" -> typed("integer", "The number of the change the note is on."),
    "line"   -> typed("string", "Text copied from the line the note goes beside."),
    "text"   -> typed("string", "What a reviewer can't see from the code: why it is so, what was considered, what it relies on. `code` may be in backticks."),
    "look"   -> typed("boolean", "True for what the reviewer has to look at: a decision, a risk, a compromise.")
  )

  private val relation = ujson.Obj(
    "type"        -> "string",
    "enum"        -> Relation.values.toList.map(_.name),
    "description" -> "main: what the commit is for. needed-first: something the main change builds on. follows: something that has to change because of it."
  )

  private val short   = typed("string", "One sentence for the commit message saying what this idea changes and why. File names are added to it.")
  private val summary = typed("string", "The first line of the commit message: what the commit does, in at most 100 characters.")
  private val problem = typed("string", "Why the commit is needed: what is wrong or missing without it, for a reader who doesn't know. Paragraphs are separated by blank lines.")
  private val solution =
    typed("string", "What the commit does about it, as a whole, and why this way. Leave out what the ideas say. May be empty when they say it all.")
  private val beforeLanding = typed("string", "What has to happen before this lands, or \"none\".")
  private val releaseNotes  = typed("string", "What users of the software will notice, or \"none\". Only when the list of changes asks for it.")
  private val trailers      = listOf(ujson.Obj("type" -> "string"), "Lines for the end of the message, such as Co-Authored-By, or release notes in the form the repository uses.")
  private val disagree = listOf(
    obj("problem", "why")(
      "problem" -> typed("string", "The id of the problem, such as comment-is-needed-3f2a9c."),
      "why"     -> typed("string", "Why it is wrong, or not worth fixing. The user reads this.")
    ),
    "Problems that the checks found and that you leave as they are. Fix the ones that are right."
  )
  private val id            = typed("string", s"The changes id that $ListName gave.")

  val CommitSchema: ujson.Value = obj("id", "summary", "problem", "solution", "ideas", "beforeLanding")(
    "id"       -> id,
    "summary"  -> summary,
    "problem"  -> problem,
    "solution" -> solution,
    "ideas" -> listOf(
      obj("title", "relation", "short", "changes")(
        "title"    -> typed("string", "The idea in a few words."),
        "relation" -> relation,
        "short"    -> short,
        "changes"  -> listOf(ujson.Obj("type" -> "integer"), "The numbers of the changes that make up the idea, in the order they are best read."),
        "notes"    -> listOf(note, "Remarks shown beside single lines, only where a reviewer would otherwise stop and wonder.")
      ),
      "Every change in the list, divided into the ideas a reviewer should take in one at a time, in reading order. Each change belongs to exactly one."
    ),
    "beforeLanding" -> beforeLanding,
    "releaseNotes"  -> releaseNotes,
    "trailers"      -> trailers,
    "disagree"      -> disagree
  )

  val AmendSchema: ujson.Value = obj("id")(
    "id"       -> id,
    "summary"  -> summary,
    "problem"  -> problem,
    "solution" -> solution,
    "ideas" -> listOf(
      obj("title")(
        "title"     -> typed("string", "The title of the idea to change, or of a new one, which then needs relation, short and changes."),
        "newTitle"  -> typed("string", "A new title for it."),
        "relation"  -> relation,
        "short"     -> short,
        "changes"   -> listOf(ujson.Obj("type" -> "integer"), "Changes to put into this idea, besides those it has. They leave the idea they were in."),
        "notes"     -> listOf(note, "Notes to add. One on a line that has a note replaces it."),
        "dropNotes" -> listOf(ujson.Obj("type" -> "string"), "The line text of notes to remove.")
      ),
      "Only the ideas that change."
    ),
    "dropIdeas"     -> listOf(ujson.Obj("type" -> "string"), "Titles of ideas to remove. Their changes then have to go into others."),
    "order"         -> listOf(ujson.Obj("type" -> "string"), "The ideas' titles in a new reading order. Only when it changes."),
    "beforeLanding" -> beforeLanding,
    "releaseNotes"  -> releaseNotes,
    "trailers"      -> trailers,
    "disagree"      -> disagree
  )

  /** The input of a tool: `explanation` is what is left of it without the other fields. */
  final case class Request[A](id: String, explanation: A, trailers: Option[Vector[String]], disagree: Vector[Disagreement])

  def commitRequest(input: ujson.Value): Request[ExplanationInput]  = read(input)
  def amendRequest(input: ujson.Value): Request[ExplanationUpdate] = read(input)

  private def read[A: upickle.default.Reader](input: ujson.Value): Request[A] =
    Try {
      val fields = input.obj
      // Some models send a nested structure as a string of JSON.
      List("ideas", "disagree").foreach(name => fields.get(name).flatMap(_.strOpt).foreach(text => fields.put(name, ujson.read(text))))
      val id = fields.remove("id").map(_.str).getOrElse(throw Refused(s"id is missing: $ListName gives it"))
      val trailers = fields.remove("trailers").map(_.arr.map(_.str).toVector)
      val disagree = fields.remove("disagree").fold(Vector.empty)(upickle.default.read[Vector[Disagreement]](_))
      Request(id, upickle.default.read[A](input), trailers, disagree)
    }.recover {
      case e: Refused => throw e
      case e          => throw Refused(s"the explanation can't be read: ${Option(e.getMessage).getOrElse(e)}")
    }.get
