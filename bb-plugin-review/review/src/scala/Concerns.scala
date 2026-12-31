package review

import bbplugin.BbApi
import reviewcore.{Block, CommitPage}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Keeps the concerns that the user and agents have with commits, and tells threads about the user's.
  *
  * @param saved called with the commit that got one, and the key of what it is about
  */
final class Concerns(bb: BbApi, store: Store, machines: Machines, commits: Commits, saved: (Repo, String, String) => Unit)(using ExecutionContext):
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
      folder = (store.places(thread) ++ store.allPlaces).find(_.repo == repo).fold(repo.name)(_.folder)
      message =
        s"""On the review page, the user has a concern with commit ${sha.take(10)} "${info.subject}" in $folder, about $about:
           |
           |$text
           |
           |If this asks for a change, change that commit itself, as the review-page skill says. If it is a question, answer it, and also put the answer on the page as a note, where the user is reading.""".stripMargin
      _ <- bb.sdk.threads.send(js.Dynamic.literal("threadId" -> thread, "mode" -> "auto", "input" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> message)))).toFuture
    yield save(repo, sha, Concern(key, text, js.Date.now()))

  /** Keeps what the user told the thread, or what the thread itself has a doubt about, and says what it was put beside.
    *
    * @param path the file it is about; the commit as a whole otherwise
    * @param line a line of that file, as the commit leaves it, to tell its blocks apart
    * @param concern makes the concern, given the key of what it is about
    */
  def record(place: Place, revision: String, path: Option[String], line: Option[Int], concern: String => Concern): Future[String] =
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
      save(place.repo, sha, concern(key))
      s"The page shows it beside $about."

  private def save(repo: Repo, sha: String, concern: Concern): Unit =
    store.save(repo, concern)
    saved(repo, sha, concern.key)

  private def named(block: Block) = block.path + lineRange(block).fold("")((from, to) => s", lines $from to $to")

  /** The first and last line that the block shows, numbered as the commit leaves the file; as it was before if none of them is left. */
  private def lineRange(block: Block): Option[(Int, Int)] =
    val now     = block.rows.flatMap(_.row.now)
    val numbers = if now.isEmpty then block.rows.flatMap(_.row.old) else now
    Option.when(numbers.nonEmpty)((numbers.min, numbers.max))
