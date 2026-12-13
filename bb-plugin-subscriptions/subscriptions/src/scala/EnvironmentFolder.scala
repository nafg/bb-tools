package subscriptions

import bbplugin.*

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

@js.native
@JSImport("node:fs/promises", JSImport.Namespace)
private object FsPromises extends js.Object:
  def lstat(path: String): js.Promise[js.Dynamic] = js.native

final class EnvironmentFolder private (bb: BbApi, environmentId: String, val path: String):
  private val MaxPaths = 100_000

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
      .recover {
        case js.JavaScriptException(e: js.Object) if Dyn.str(e.asInstanceOf[js.Dynamic].code) == "ENOENT" => None
      }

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
          .map(environment => EnvironmentFolder(bb, id, Dyn.str(environment.path)))
