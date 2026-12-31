package review

import reviewcore.Hash

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Checkouts of the plugin's own, one beside each worktree a thread commits in, for compiling commits the worktree has moved on from. What
  * the build tool keeps in one makes the next compile there quick.
  */
final class SideCheckouts(store: Store, machines: Machines)(using ExecutionContext):
  private val UnusedAfterMs = 3 * 24 * 60 * 60 * 1000.0

  private def nameFor(place: Place) = s"${place.repo.name}-${Hash.of(place.folder).take(10)}"

  /** The checkout beside the place's worktree, with the commit checked out in it. */
  def at(place: Place, sha: String): Future[String] =
    machines.call(place.repo.machine, Calls.checkOut, Calls.CheckOut(place.repo.folder, place.folder, nameFor(place), sha)).map { folder =>
      store.useCheckout(folder, place.repo)
      folder
    }

  /** Removes the checkouts beside the thread's worktrees, unless another thread commits in the same one. */
  def threadEnded(thread: String): Future[Unit] =
    val shared = store.allPlaces.filter(_.thread != thread).map(p => (p.repo, p.folder)).toSet
    val ended  = store.places(thread).filterNot(p => shared((p.repo, p.folder))).map(p => (p.repo, nameFor(p))).toSet
    remove(store.checkouts.filter((folder, repo, _) => ended((repo, folder.split('/').last))))

  def removeUnused(): Future[Unit] = remove(store.checkouts.filter(_._3 < js.Date.now() - UnusedAfterMs))

  private def remove(checkouts: Vector[(String, Repo, Double)]): Future[Unit] =
    Commits.inTurn(checkouts) { case (folder, repo, _) =>
      machines.call(repo.machine, Calls.removeCheckout, Calls.RemoveCheckout(repo.folder, folder)).map(_ => store.forgetCheckout(repo, folder))
        // What can't be removed now, such as when the machine is away, stays on the list for removeUnused.
        .recover { case _: MachineFailed => () }
    }.map(_ => ())
