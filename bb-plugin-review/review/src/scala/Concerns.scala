package review

import reviewcore.{Block, CommitPage}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Keeps what the user has to say about commits, their concerns and their answers to agents' questions, and passes it on to the threads.
  *
  * @param saved    called with the commit that got a concern, and the key of what it is about
  * @param reasked  called with a commit when a question about it is new, answered or withdrawn
  */
final class Concerns(store: Store, machines: Machines, commits: Commits, saved: (Repo, String, String) => Unit, reasked: (Repo, String) => Unit)(using ExecutionContext):
  /** Keeps what the user wrote on the page, and passes it on.
    *
    * @param thread the one whose page it is, even if the commit is a sub-thread's
    */
  def send(thread: String, repo: Repo, sha: String, key: String, text: String): Future[Unit] =
    for
      info <- machines.git(repo).info(sha)
      page <- commits.pageOf(repo, sha)
      about = page.ideas.flatMap(_.blocks).find(_.key == key).map(named)
        .orElse(Option.when(key == CommitPage.messageKey(info.message))("the commit as a whole"))
        .getOrElse(throw Refused("this part of the commit has changed since. Reload the page"))
      message =
        s"""On the review page, the user has a concern with commit ${sha.take(10)} "${info.subject}" in ${folderOf(thread, repo)}, about $about:
           |
           |$text
           |
           |If this asks for a change, change that commit itself, as the review-page skill says. If it is a question, answer it, and also put the answer on the page as a note, where the user is reading.""".stripMargin
      _ <- commits.tell(thread, message)
    yield save(repo, sha, Concern(key, text, js.Date.now()))

  private def folderOf(thread: String, repo: Repo) = (store.places(thread) ++ store.allPlaces).find(_.repo == repo).fold(repo.name)(_.folder)

  /** Keeps what the user told the thread, and says what it was put beside. */
  def record(place: Place, part: Concerns.PartOfCommit, text: String): Future[String] =
    find(place, part).map { (sha, key, named) =>
      save(place.repo, sha, Concern(key, text, js.Date.now()))
      s"The page shows it beside $named."
    }

  /** Keeps a question of the thread's, and says its number and what it was put beside.
    *
    * @param question makes it, given the key of what it is about
    */
  def ask(place: Place, part: Concerns.PartOfCommit, question: String => AgentQuestion): Future[String] =
    find(place, part).map { (sha, key, named) =>
      val id = store.save(place.repo, sha, question(key))
      reasked(place.repo, sha)
      s"The page shows it as question $id, beside $named. When the user answers it in the chat, call ${Tools.AnswerName} with that number and what they said."
    }

  /** Keeps the user's answer to a question, in place of an earlier one.
    *
    * @param passOnTo the thread on whose page the user gave it; none if the user told a thread
    */
  def answer(id: Int, text: String, choice: Option[Int], passOnTo: Option[String]): Future[String] =
    val (repo, sha, question) = existing(id)
    val choices               = question.decision.toVector.flatMap(_.choices)
    val taken = choice.map(n => choices.lift(n - 1).getOrElse(throw Refused(if choices.isEmpty then s"question $id has no choices: give only the text" else s"question $id has choices 1 to ${choices.length}")))
    if taken.isEmpty && text.isBlank then throw Refused("what is the answer?")
    val said = (taken.map(c => s"${choice.fold("")(n => s"$n. ")}${c.title}") ++ Some(text).filterNot(_.isBlank)).mkString("\n\n")
    passOnTo.fold(Future.unit) { thread =>
      machines.git(repo).info(sha).flatMap(info => commits.tell(thread,
        s"""On the review page, the user answered question $id about commit ${sha.take(10)} "${info.subject}" in ${folderOf(thread, repo)}.
           |
           |The question: ${question.text}
           |
           |The answer:
           |
           |$said
           |
           |The page keeps the answer. If it asks for a change, change that commit itself, as the review-page skill says.""".stripMargin
      ))
    }.map { _ =>
      store.updateAgentQuestion(id, question.copy(answer = Some(AgentQuestion.UserAnswer(text, choice, js.Date.now()))))
      reasked(repo, sha)
      s"The page shows it as the answer to question $id."
    }

  def withdraw(id: Int): Future[String] =
    val (repo, sha, question) = existing(id)
    store.updateAgentQuestion(id, question.copy(withdrawn = true))
    reasked(repo, sha)
    Future.successful(s"The page doesn't show question $id any more.")

  private def existing(id: Int) = store.agentQuestion(id).getOrElse(throw Refused(s"there is no question $id"))

  /** The commit, the key of the part of it that is meant, and what that part is called. */
  private def find(place: Place, part: Concerns.PartOfCommit): Future[(String, String, String)] =
    import part.{line, path, revision}
    for
      sha  <- machines.git(place).resolve(revision).map(_.getOrElse(throw Refused(s"there is no commit $revision")))
      info <- machines.git(place).info(sha)
      page <- commits.pageOf(place.repo, sha)
    yield
      val (key, about) = path match
        case None => (CommitPage.messageKey(info.message), "the commit as a whole")
        case Some(file) =>
          page.ideas.flatMap(_.blocks).filter(_.path == file) match
            case Vector() => throw Refused(s"${sha.take(10)} doesn't change $file. It changes ${page.ideas.flatMap(_.blocks).map(_.path).distinct.mkString(", ")}")
            case blocks =>
              val block = line.fold(blocks)(l => blocks.filter(b => lineRange(b).exists((from, to) => from <= l && l <= to))) match
                case Vector(only) => only
                case _            => throw Refused(s"which part of it? Give a line in one of these: ${blocks.map(named).mkString("; ")}")
              (block.key, named(block))
      (sha, key, about)

  private def save(repo: Repo, sha: String, concern: Concern): Unit =
    store.save(repo, concern)
    saved(repo, sha, concern.key)

  private def named(block: Block) = block.path + lineRange(block).fold("")((from, to) => s", lines $from to $to")

  /** The first and last line that the block shows, numbered as the commit leaves the file; as it was before if none of them is left. */
  private def lineRange(block: Block): Option[(Int, Int)] =
    val now     = block.rows.flatMap(_.row.now)
    val numbers = if now.isEmpty then block.rows.flatMap(_.row.old) else now
    Option.when(numbers.nonEmpty)((numbers.min, numbers.max))

object Concerns:
  /** A part of a commit, as an agent names it.
    *
    * @param path a file; the commit as a whole otherwise
    * @param line a line of that file, as the commit leaves it, to tell its blocks apart
    */
  final case class PartOfCommit(revision: String, path: Option[String], line: Option[Int])
