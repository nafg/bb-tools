package reviewcore

import upickle.default.Writer

/** An idea as the page shows it. A note's `change` is one of its blocks' `pieces`. */
final case class PageIdea(title: String, relation: Option[String], main: Boolean, short: String, blocks: Vector[Block], notes: Vector[Note]) derives Writer

/** @param explained whether the author explained the commit; if not, each file is an idea of its own */
final case class CommitPage(explained: Boolean, ideas: Vector[PageIdea]) derives Writer:
  def tickKeys: Vector[String] = ideas.flatMap(_.blocks.map(_.key)).distinct

object CommitPage:
  /** Pieces the explanation doesn't mention come last, as an idea of their own. */
  def of(files: Vector[FileDiff], explanation: Option[Explanation]): CommitPage =
    val pieces = Pieces.of(files)
    explanation match
      case None =>
        val ideas = files.map(f => PageIdea(f.path, None, false, "", Blocks.of(files, pieces.filter(_.path == f.path)), Vector.empty))
        CommitPage(false, ideas.filter(_.blocks.nonEmpty))
      case Some(explained) =>
        val byKey = pieces.map(p => p.key -> p).toMap
        val ideas = explained.ideas.map { idea =>
          PageIdea(
            idea.title,
            Some(idea.relation.label),
            idea.relation == Relation.Main,
            idea.short,
            Blocks.of(files, idea.changes.flatMap(byKey.get)),
            idea.notes.filter(n => byKey.contains(n.change))
          )
        }
        val placed = explained.ideas.flatMap(_.changes).toSet
        val rest   = pieces.filterNot(p => placed(p.key))
        CommitPage(
          true,
          ideas ++ Option.when(rest.nonEmpty)(PageIdea("Not explained", None, false, "", Blocks.of(files, rest), Vector.empty))
        )

  /** Whether an explanation written for other content still fits these pieces: it places each of them, and nothing else. */
  def fits(explanation: Explanation, pieces: Vector[Piece]): Boolean =
    explanation.ideas.flatMap(_.changes).sortBy(_.text) == pieces.map(_.key).sortBy(_.text)

  /** The key of the tick on a commit's message. */
  def messageKey(message: String): String = Hash.of(s"message\n${message.trim}")
