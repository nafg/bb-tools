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
     else Git(place.repo.folder)("worktree", "add", "--quiet", "--force", "--detach", folder, sha)).flatMap(_ => linkIncluded(place.folder, folder)).map(_ => folder)

  /** Gives the checkout the files that git doesn't track but `.worktreeinclude` says every worktree needs, such as a build's settings. They
    * are linked, since they can hold passwords, which shouldn't be in one more place.
    */
  private def linkIncluded(from: String, to: String): Future[Unit] =
    if !Fs.existsSync(s"$from/.worktreeinclude") then Future.unit
    else
      Git(from)("ls-files", "--others", "--ignored", "--exclude-from=.worktreeinclude", "-z").map(_.split('\u0000').filter(_.nonEmpty)).map(_.foreach { file =>
        if !Fs.existsSync(s"$to/$file") then
          Fs.mkdirSync(s"$to/${file.split('/').init.mkString("/")}", js.Dynamic.literal("recursive" -> true))
          // A link left from before may point to a file that is gone, which existsSync doesn't see.
          Fs.rmSync(s"$to/$file", js.Dynamic.literal("force" -> true))
          Fs.symlinkSync(s"$from/$file", s"$to/$file")
      })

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
