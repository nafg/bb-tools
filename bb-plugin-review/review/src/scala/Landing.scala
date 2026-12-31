package review

import bbplugin.BbApi

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js

/** Moves the branch that commits go to over those the user has approved on the page.
  *
  * @param landed called with the last commit that has landed
  */
final class Landing(bb: BbApi, store: Store, builds: Builds, machines: Machines, commits: Commits, landed: (Repo, String) => Unit)(using ExecutionContext):
  /** Lands the branch's commits from the first one on, as far as all of each is approved, and says how that went.
    *
    * @param prepared  whether what the commits say has to happen before they land has happened
    * @param checkOnly whether to only say what would land
    */
  def land(thread: String, folder: Option[String], prepared: Boolean, checkOnly: Boolean): Future[String] =
    for
      place <- commits.placeOf(thread, folder)
      git = machines.git(place)
      _    <- git.succeeds("show-ref", "--verify", "--quiet", s"refs/heads/${place.base}").flatMap(refuseUnless(_, s"${place.base} isn't a local branch, so nothing can land on it"))
      open <- commits.commitsIn(place).map(_.collect { case (c, false) => c })
      _    <- commits.reconcile(place, open)
      left <- Commits.inTurn(open)(c => whyNotReady(place.repo, c).map(c -> _))
      (ready, rest) = left.span((_, why) => why.isEmpty)
      stop          = rest.headOption.fold("")((c, why) => s"\nIt stops at ${named(c)}: ${why.mkString}.")
      after         = rest.drop(1).collect { case (c, None) => named(c) }
      report        = stop + (if after.isEmpty then "" else s"\nFully approved, but after that one: ${after.mkString(", ")}.")
      _      <- refuseUnless(ready.nonEmpty, if open.isEmpty then s"${place.base} has all the commits already" else s"nothing can land yet.$report")
      behind <- git("rev-list", "--count", s"HEAD..${place.base}").map(_.trim)
      _ <- refuseUnless(
        behind == "0",
        s"${place.base} has $behind commits that this branch doesn't. Rebase onto ${place.base}, then call this again. Approvals stay on everything the rebase doesn't change."
      )
      landing = ready.map(_._1)
      list    = landing.map(c => s"\n- ${named(c)}").mkString
      before = landing.flatMap(c => store.explanation(place.repo, c.sha).flatMap(_.beforeLanding).map(todo => s"\n- ${named(c)}: $todo")).mkString
      result <-
        if checkOnly then
          Future.successful(s"These would land on ${place.base}:$list$report" + (if before.isEmpty then "" else s"\nBefore that, this has to happen:$before"))
        else
          for
            _        <- refuseUnless(prepared || before.isEmpty, s"nothing has landed, because this has to happen first:$before\nOnce it has, call this again with prepared.")
            unknown  <- compileAll(place, landing)
            _        <- fastForward(place, git, place.base, landing.last.sha)
          yield
            landed(place.repo, landing.last.sha)
            s"${place.base} is now at ${landing.last.sha.take(10)}. Landed:$list$report$unknown"
    yield result

  /** Asks the thread to land its commits: a rebase, and the checks a project wants first, are for it to do. */
  def ask(thread: String, folder: String): Future[Unit] =
    val text =
      s"""The user pressed Land on the review page: land the commits in $folder that are fully approved.
         |
         |Bring the branch up to date with the branch it goes to if that has moved on, make sure that each commit passes the checks this project
         |requires, and then call ${Tools.LandName} with that folder (or run `bb review land --folder $folder`).""".stripMargin
    bb.sdk.threads
      .send(js.Dynamic.literal("threadId" -> thread, "mode" -> "auto", "input" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> text))))
      .toFuture
      .map(_ => ())

  private def named(c: CommitInfo) = s"${c.sha.take(10)} \"${c.subject}\""

  private def refuseUnless(ok: Boolean, why: => String): Future[Unit] = if ok then Future.unit else Future.failed(Refused(why))

  private def whyNotReady(repo: Repo, commit: CommitInfo): Future[Option[String]] =
    if commit.parents.length > 1 then Future.successful(Some("it is a merge, and those aren't reviewed"))
    else
      commits.pageOf(repo, commit.sha).map { page =>
        val blocks  = page.ideas.flatMap(_.blocks)
        val ticked  = store.ticked(repo, page.tickKeys)
        val files   = blocks.filterNot(b => ticked(b.key)).map(_.path).distinct
        val message = reviewcore.CommitPage.messageKey(commit.message)
        val left    = Option.when(store.ticked(repo, List(message)).isEmpty)("its message") ++ files
        Option.when(left.nonEmpty)(s"not approved yet: ${left.mkString(", ")}")
      }

  /** Compiles those of the commits that haven't been, and waits for it. Refuses if one doesn't compile. Returns a remark on those for which
    * that couldn't be found out, which don't keep the commits from landing.
    */
  private def compileAll(place: Place, landing: Vector[CommitInfo]): Future[String] =
    def build(c: CommitInfo) = store.build(place.repo, c.sha)
    landing.filter(c => build(c).forall(_.state == BuildState.Unknown)).foreach(c => builds.request(place, c.sha))
    val until = js.Date.now() + 5 * 60 * 1000
    def waitForBuilds: Future[Unit] =
      if !landing.exists(c => build(c).exists(b => b.state == BuildState.Queued || b.state == BuildState.Running)) then Future.unit
      else if js.Date.now() > until then Future.failed(Refused("nothing has landed yet, because the commits are still being compiled. Call this again in a few minutes"))
      else
        val second = Promise[Unit]()
        val _ = js.timers.setTimeout(1000)(second.success(()))
        second.future.flatMap(_ => waitForBuilds)
    waitForBuilds.flatMap { _ =>
      val failed = landing.filter(c => build(c).exists(_.state == BuildState.Failed))
      val unsure = landing.flatMap(c => build(c).filter(_.state == BuildState.Unknown).map(b => s"\n- ${named(c)}: ${b.why}"))
      refuseUnless(failed.isEmpty, s"nothing has landed, because these don't compile: ${failed.map(named).mkString(", ")}. Their pages show the errors")
        .map(_ => if unsure.isEmpty then "" else s"\nThe plugin couldn't compile these:${unsure.mkString}")
    }

  /** Git refuses this unless it is a fast-forward. */
  private def fastForward(place: Place, git: Git, branch: String, to: String): Future[Unit] =
    git("for-each-ref", "--format=%(worktreepath)", s"refs/heads/$branch").map(_.trim).flatMap { checkout =>
      // A branch that is checked out has to be moved from the worktree that has it, which updates the files there too.
      if checkout.nonEmpty then machines.git(place.repo.machine, checkout)("merge", "--ff-only", "--quiet", to) else git("push", "--quiet", ".", s"$to:refs/heads/$branch")
    }.map(_ => ())
