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
    releaseNotes: String = ""
) derives Reader

object ExplanationInput:
  private val LongestSummary = 100

  /** Whether the text of a field that can be "none" says something else. */
  def isGiven(text: String): Boolean = !text.isBlank && !text.trim.stripSuffix(".").equalsIgnoreCase("none")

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
      def given_(text: String) = Option(text.trim).filter(isGiven)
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

/** What an agent changes in one idea of a commit it already explained.
  *
  * @param title   the idea's title now; a title no idea has makes a new idea
  * @param changes put into this idea, out of whichever they are in
  * @param notes   added; one on a line that has a note of this idea takes its place
  * @param dropNotes the lines whose notes are removed
  */
@allowUnknownKeys(false)
final case class IdeaUpdate(
    title: String,
    newTitle: Option[String] = None,
    relation: Option[Relation] = None,
    short: Option[String] = None,
    changes: Vector[Int] = Vector.empty,
    notes: Vector[NoteInput] = Vector.empty,
    dropNotes: Vector[String] = Vector.empty
) derives Reader

/** What an agent changes in the explanation of a commit; what isn't given stays.
  *
  * @param order the titles of the ideas in the order they are to have; those left out come after
  */
@allowUnknownKeys(false)
final case class ExplanationUpdate(
    summary: Option[String] = None,
    problem: Option[String] = None,
    solution: Option[String] = None,
    ideas: Vector[IdeaUpdate] = Vector.empty,
    dropIdeas: Vector[String] = Vector.empty,
    order: Vector[String] = Vector.empty,
    beforeLanding: Option[String] = None,
    releaseNotes: Option[String] = None
) derives Reader

/** An explanation taken over to a commit that has changed since.
  *
  * @param lostNotes notes whose line is gone
  */
final case class Carried(explanation: ExplanationInput, lostNotes: Vector[Note])

object ExplanationUpdate:
  /** How much of the smaller of two pieces has to be in the other for it to be a new version of it. */
  private val AlikeEnough = 0.4

  def carry(explanation: Explanation, before: Vector[Piece], now: Vector[Piece]): Carried =
    val nowKeys = now.map(_.key).toSet
    val gone    = before.filterNot(p => nowKeys(p.key))
    val fresh   = now.filterNot(p => before.exists(_.key == p.key))
    // Each new piece goes where the piece it is most like was. Several may come from one, when a change now stands between them.
    val successors = fresh.flatMap(p => gone.map(old => old -> alike(old, p)).filter(_._2 >= AlikeEnough).maxByOption(_._2).map((old, _) => old.key -> p)).groupMap(_._1)(_._2)
    val same       = now.map(p => p.key -> p).toMap
    def nowAt(key: PieceKey): Vector[Piece] = same.get(key).toVector ++ successors.getOrElse(key, Vector.empty)

    val (ideas, lost) = explanation.ideas.map { idea =>
      val changes = idea.changes.flatMap(nowAt).map(_.number).distinct
      val (kept, lost) = idea.notes.partitionMap { n =>
        nowAt(n.change).find(_.rows.exists(_.text.contains(n.line))).map(p => NoteInput(p.number, n.line, n.text, n.look)).toLeft(n)
      }
      (IdeaInput(idea.title, idea.relation, idea.short, changes, kept), lost)
    }.unzip
    Carried(
      ExplanationInput(
        explanation.summary,
        explanation.problem,
        explanation.solution,
        ideas.filter(_.changes.nonEmpty),
        explanation.beforeLanding.getOrElse(""),
        explanation.releaseNotes.getOrElse("")
      ),
      lost.flatten
    )

  /** The share of the smaller piece's lines that the other has too; 0 for pieces of different files. */
  private def alike(a: Piece, b: Piece): Double =
    def lines(p: Piece) = p.rows.map(_.text.trim).filter(_.nonEmpty)
    val (x, y)          = (lines(a), lines(b))
    if a.path != b.path || a.rows.isEmpty != b.rows.isEmpty then 0
    else if a.rows.isEmpty then 1
    else if x.isEmpty || y.isEmpty then 0
    else x.intersect(y).length.toDouble / x.length.min(y.length)

  /** Applies the update, or says which ideas it names that aren't there. Whether the result is complete is for [[ExplanationInput.resolve]]. */
  def apply(to: ExplanationInput, update: ExplanationUpdate): Either[Vector[String], ExplanationInput] =
    val titles   = to.ideas.map(_.title)
    val unknown  = update.dropIdeas.diff(titles)
    val updated = update.ideas.foldLeft(to.ideas.filterNot(i => update.dropIdeas.contains(i.title))) { (ideas, u) =>
      val without = ideas.map(i => if i.title == u.title then i else i.copy(changes = i.changes.diff(u.changes), notes = i.notes.filterNot(n => u.changes.contains(n.change))))
      def merged(i: IdeaInput) =
        val replaced = u.dropNotes ++ u.notes.map(_.line)
        i.copy(
          title = u.newTitle.getOrElse(i.title),
          relation = u.relation.getOrElse(i.relation),
          short = u.short.getOrElse(i.short),
          changes = i.changes ++ u.changes.diff(i.changes),
          notes = i.notes.filterNot(n => replaced.contains(n.line)) ++ u.notes
        )
      if without.exists(_.title == u.title) then without.map(i => if i.title == u.title then merged(i) else i)
      else without :+ merged(IdeaInput(u.title, Relation.Follows, "", Vector.empty))
    }
    val names      = updated.map(_.title)
    val misordered = update.order.diff(names)
    val incomplete = update.ideas.filter(u => !titles.contains(u.title) && (u.short.isEmpty || u.relation.isEmpty)).map(_.title)
    val problems = Vector(
      Option.when(unknown.nonEmpty)(s"dropIdeas names ideas that aren't there: ${unknown.mkString("; ")}"),
      Option.when(misordered.nonEmpty)(s"order names ideas that aren't there: ${misordered.mkString("; ")}"),
      Option.when(incomplete.nonEmpty)(s"a new idea needs a relation and a short, and no idea has the title: ${incomplete.mkString("; ")}")
    ).flatten
    if problems.nonEmpty then Left(problems)
    else
      Right(
        ExplanationInput(
          update.summary.getOrElse(to.summary),
          update.problem.getOrElse(to.problem),
          update.solution.getOrElse(to.solution),
          // An idea whose changes all went elsewhere is no longer one.
          updated.filter(_.changes.nonEmpty).sortBy(i => update.order.indexOf(i.title) match { case -1 => update.order.length; case n => n }),
          update.beforeLanding.getOrElse(to.beforeLanding),
          update.releaseNotes.getOrElse(to.releaseNotes)
        )
      )

  /** An explanation as an agent sees it before it updates it, with the changes no idea has. */
  def listing(carried: Carried, pieces: Vector[Piece]): String =
    val e       = carried.explanation
    val missing = pieces.map(_.number).diff(e.ideas.flatMap(_.changes))
    val ideas = e.ideas.map { i =>
      val notes = i.notes.map(n => s"\n    note${if n.look then " (look)" else ""} on change ${n.change}, at \"${n.line}\": ${n.text}")
      s"- \"${i.title}\" (${i.relation.name}), changes ${i.changes.mkString(", ")}\n    ${i.short}${notes.mkString}"
    }
    List(
      s"summary: ${e.summary}\nproblem: ${e.problem}\nsolution: ${e.solution}\nbeforeLanding: ${e.beforeLanding}\nreleaseNotes: ${e.releaseNotes}",
      s"ideas:\n${ideas.mkString("\n")}",
      if missing.isEmpty then "Every change is in an idea." else s"In no idea yet: ${missing.mkString(", ")}.",
      if carried.lostNotes.isEmpty then "" else s"These notes are lost, because their line is gone:\n${carried.lostNotes.map(n => s"- at \"${n.line}\": ${n.text}").mkString("\n")}"
    ).filter(_.nonEmpty).mkString("\n\n")
