package reviewcore

import upickle.default.{ReadWriter, Reader}
import upickle.implicits.allowUnknownKeys

/** How an idea stands to the main change of its commit. */
enum Relation(val name: String, val label: String):
  case Main        extends Relation("main", "The main change")
  case NeededFirst extends Relation("needed-first", "Needed first")
  case Follows     extends Relation("follows", "Follows from it")

object Relation:
  given ReadWriter[Relation] = upickle.default.readwriter[String].bimap(
    _.name,
    name =>
      Relation.values.find(_.name == name).getOrElse(
        throw upickle.core.Abort(s"relation is one of ${Relation.values.map(_.name).mkString(", ")}, not \"$name\"")
      )
  )

/** A remark beside one line of the diff. `line` is text found in that line; `look` marks one the reviewer shouldn't miss. */
final case class Note(change: PieceKey, line: String, text: String, look: Boolean) derives ReadWriter

final case class Idea(title: String, relation: Relation, short: String, changes: Vector[PieceKey], notes: Vector[Note]) derives ReadWriter

/** What the author of a commit says about it. It is kept apart from the commit, whose message is written from it. */
final case class Explanation(
    summary: String,
    problem: String,
    solution: String,
    ideas: Vector[Idea],
    beforeLanding: Option[String],
    releaseNotes: Option[String]
) derives ReadWriter

/** An explanation as an agent gives it, naming pieces by their number in the listing it was shown. */
@allowUnknownKeys(false)
final case class NoteInput(change: Int, line: String, text: String, look: Boolean = false) derives Reader

@allowUnknownKeys(false)
final case class IdeaInput(title: String, relation: Relation, short: String, changes: Vector[Int], notes: Vector[NoteInput] = Vector.empty)
    derives Reader

@allowUnknownKeys(false)
final case class ExplanationInput(
    summary: String,
    problem: String,
    solution: String,
    ideas: Vector[IdeaInput],
    beforeLanding: String,
    releaseNotes: String
) derives Reader

object ExplanationInput:
  private val LongestSummary = 100

  /** The explanation, or everything that is wrong with it. */
  def resolve(input: ExplanationInput, pieces: Vector[Piece]): Either[Vector[String], Explanation] =
    val byNumber = pieces.map(p => p.number -> p).toMap
    val placed   = input.ideas.flatMap(_.changes)
    val unknown  = placed.filterNot(byNumber.contains).distinct
    val twice    = placed.diff(placed.distinct).distinct
    val missing  = pieces.map(_.number).diff(placed)
    def list(numbers: Vector[Int]) = numbers.mkString(", ")

    val aboutNotes = for
      idea    <- input.ideas
      note    <- idea.notes
      problem <- byNumber.get(note.change) match
        case _ if !idea.changes.contains(note.change) => Some(s"a note of \"${idea.title}\" is on change ${note.change}, which isn't in that idea")
        case Some(piece) if !piece.rows.exists(_.text.contains(note.line)) =>
          val holders = pieces.filter(_.rows.exists(_.text.contains(note.line))).map(_.number)
          val where   = if holders.isEmpty then "and neither does any other" else s"but change ${list(holders)} does"
          Some(s"a note of \"${idea.title}\" quotes \"${note.line}\", which no line of change ${note.change} contains, $where")
        case _ => None
    yield problem

    val problems = Vector(
      Option.when(input.summary.isBlank)("summary is empty"),
      Option.when(input.summary.contains('\n'))("summary has to be one line"),
      Option.when(input.summary.length > LongestSummary)(s"summary is ${input.summary.length} characters; at most $LongestSummary fit"),
      Option.when(input.ideas.isEmpty)("there are no ideas"),
      Option.when(input.ideas.nonEmpty && !input.ideas.exists(_.relation == Relation.Main))("no idea is the main change"),
      Option.when(unknown.nonEmpty)(s"there is no change ${list(unknown)}"),
      Option.when(twice.nonEmpty)(s"these changes are in more than one place: ${list(twice)}"),
      Option.when(missing.nonEmpty)(s"these changes are in no idea: ${list(missing)}")
    ).flatten ++ input.ideas.filter(_.changes.isEmpty).map(i => s"the idea \"${i.title}\" has no changes") ++ aboutNotes

    if problems.nonEmpty then Left(problems)
    else
      def given_(text: String) = Option(text.trim).filterNot(t => t.isEmpty || t.stripSuffix(".").equalsIgnoreCase("none"))
      Right(
        Explanation(
          input.summary.trim,
          input.problem.trim,
          input.solution.trim,
          input.ideas.map { i =>
            Idea(
              i.title.trim,
              i.relation,
              i.short.trim,
              i.changes.map(byNumber(_).key),
              i.notes.map(n => Note(byNumber(n.change).key, n.line, n.text.trim, n.look))
            )
          },
          given_(input.beforeLanding),
          given_(input.releaseNotes)
        )
      )
