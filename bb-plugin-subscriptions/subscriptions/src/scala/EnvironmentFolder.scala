package subscriptions

import bbplugin.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:fs/promises", JSImport.Namespace)
private object FsPromises extends js.Object:
  def lstat(path: String): js.Promise[js.Dynamic]                     = js.native
  def readFile(path: String, encoding: String): js.Promise[String] = js.native

@js.native
@JSImport("node:path", JSImport.Namespace)
private object NodePath extends js.Object:
  def resolve(from: String, to: String): String = js.native

/** The folder of a bb environment, and the branch bb says is checked out there, if any. */
final class EnvironmentFolder private (bb: BbApi, environmentId: String, val path: String, branch: Option[String]):
  private val MaxPaths = 100_000

  private def isMissing(e: Throwable): Boolean = e match
    case js.JavaScriptException(error: js.Object) => Dyn.str(error.asInstanceOf[js.Dynamic].code) == "ENOENT"
    case _                                         => false

  /** The text of the file at `file`, or None when there is none. */
  private def readIfThere(file: String): Future[Option[String]] =
    FsPromises.readFile(file, "utf8").toFuture.map(Some(_)).recover { case e if isMissing(e) => None }

  /** The git directory that holds the branches of the repository this folder checks out: its `.git`, or, for a
    * worktree, whose `.git` is a file naming its own git directory, the directory that one names as common.
    */
  private def commonGitDir(): Future[Option[String]] =
    readIfThere(s"$path/.git").recover { case _ => None }.flatMap {
      case None => // a directory, or no .git at all
        FsPromises.lstat(s"$path/.git").toFuture.map(_ => Some(s"$path/.git")).recover { case e if isMissing(e) => None }
      case Some(pointer) =>
        val gitDir = NodePath.resolve(path, pointer.trim.stripPrefix("gitdir:").trim)
        readIfThere(s"$gitDir/commondir").map(_.fold(gitDir)(common => NodePath.resolve(gitDir, common.trim))).map(Some(_))
    }

  /** Git's log of where this folder's branch has pointed (its reflog), or "" when no branch is checked out, the
    * folder isn't in a git repository, or git kept no log.
    */
  def branchLog(): Future[String] =
    branch.fold(Future.successful("")) { name =>
      commonGitDir().flatMap(_.fold(Future.successful(""))(dir => readIfThere(s"$dir/logs/refs/heads/$name").map(_.getOrElse(""))))
    }

  /** What is in the folder, other than what git ignores: paths relative to it, those of folders ending in `/`. */
  private def contents(): Future[Seq[String]] =
    bb.sdk.environments
      .paths(
        js.Dynamic.literal(
          "environmentId"      -> environmentId,
          "folders"            -> "main",
          "includeFiles"       -> "true",
          "includeDirectories" -> "true",
          "limit"              -> MaxPaths.toString
        )
      )
      .toFuture
      .flatMap { listing =>
        if listing.truncated.asInstanceOf[Any] == true then
          Future.failed(IllegalStateException(s"$path holds more than $MaxPaths files and folders"))
        else
          Future.successful(
            listing.paths.asInstanceOf[js.Array[js.Dynamic]].toSeq
              .map(entry => Dyn.str(entry.path) + (if Dyn.str(entry.kind) == "directory" then "/" else ""))
          )
      }

  /** When what is at `relativePath` last changed, in epoch milliseconds; None when nothing is there. */
  private def changedAt(relativePath: String): Future[Option[Double]] =
    FsPromises.lstat(s"$path/$relativePath").toFuture
      // Moving a file leaves its modified time alone, but not its ctime.
      .map(stat => Dyn.number(stat.ctimeMs))
      .recover { case e if isMissing(e) => None }

  /** Each file and folder here, as a path relative to this folder, with when it last changed, in epoch milliseconds.
    * Folders end in `/`; this folder itself is `./`. A deleted file shows only as a change to the folder it was in.
    * What git ignores is left out.
    */
  def lastChanges(): Future[Seq[(String, Double)]] =
    for
      // Fails when the folder isn't on this machine. Otherwise it would look as if nothing in it had changed.
      _        <- FsPromises.lstat(path).toFuture
      contents <- contents()
      changes  <- Future.traverse("./" +: contents)(p => changedAt(p).map(_.map(p -> _)))
    yield changes.flatten

object EnvironmentFolder:
  def of(bb: BbApi, environmentId: Option[String]): Future[EnvironmentFolder] =
    environmentId match
      case None => Future.failed(IllegalStateException("the thread doesn't work in a folder"))
      case Some(id) =>
        bb.sdk.environments.get(js.Dynamic.literal("environmentId" -> id)).toFuture
          .map { environment =>
            val branch = Some(Dyn.str(environment.branchName)).filter(_.nonEmpty)
            EnvironmentFolder(bb, id, Dyn.str(environment.path), branch)
          }
