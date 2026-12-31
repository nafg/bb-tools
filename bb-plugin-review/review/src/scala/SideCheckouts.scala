package review

import reviewcore.Hash

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Checkouts of the plugin's own, one beside each worktree a thread commits in, for compiling commits the worktree has moved on from. What
  * the build tool keeps in one makes the next compile there quick.
  */
final class SideCheckouts(store: Store)(using ExecutionContext):
  // Not in the thread's storage: the home folder's cache is often on a larger disk, and what is there is known to be expendable.
  private val root = s"${Os.homedir()}/.cache/bb-plugin-review"

  private val UnusedAfterMs = 3 * 24 * 60 * 60 * 1000.0

  private def folderFor(place: Place) = s"$root/${place.repo.folder.stripSuffix("/.git").split('/').last}-${Hash.of(place.folder).take(10)}"

  /** The checkout beside the place's worktree, with the commit checked out in it. */
  def at(place: Place, sha: String): Future[String] =
    val folder = folderFor(place)
    store.useCheckout(folder, place.repo)
    (if Fs.existsSync(s"$folder/.git") then Git(folder)("checkout", "--quiet", "--force", "--detach", sha)
     else Git(place.repo.folder)("worktree", "add", "--quiet", "--force", "--detach", folder, sha)).map(_ => folder)

  /** Removes the checkouts beside the thread's worktrees, unless another thread commits in the same one. */
  def threadEnded(thread: String): Future[Unit] =
    val shared = store.allPlaces.filter(_.thread != thread).map(_.folder).toSet
    val ended  = store.places(thread).filterNot(p => shared(p.folder)).map(folderFor).toSet
    remove(store.checkouts.filter(c => ended(c._1)))

  def removeUnused(): Future[Unit] = remove(store.checkouts.filter(_._3 < js.Date.now() - UnusedAfterMs))

  private def remove(checkouts: Vector[(String, Repo, Double)]): Future[Unit] =
    checkouts.foldLeft(Future.unit) { case (before, (folder, repo, _)) =>
      before.flatMap { _ =>
        // Twice forced, since a build leaves files git doesn't know, and a killed git may have left it locked.
        Git(repo.folder)("worktree", "remove", "--force", "--force", folder)
          .recover { case _: GitFailed => "" }
          .map { _ =>
            // What git didn't take as its worktree is still the plugin's own folder.
            Fs.rmSync(folder, js.Dynamic.literal("recursive" -> true, "force" -> true))
            store.forgetCheckout(folder)
          }
      }
    }
