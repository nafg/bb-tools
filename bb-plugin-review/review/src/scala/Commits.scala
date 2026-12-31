package review

import bbplugin.{BbApi, Dyn}
import reviewcore.*
import upickle.default.writeJs

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Something the caller has to do differently; the message says what. */
final class Refused(message: String) extends Exception(message)

/** What an agent was shown a numbered list of, which it may then explain. */
enum Listed:
  /** Changes for a new commit.
    *
    * @param base what the staged changes were compared to
    */
  case Staged(place: Place, base: String, tree: String)

  /** A commit there already is, with what is staged folded in, if that was asked for. */
  case Existing(place: Place, fold: Boolean, rewrite: Rewrite)

  def place: Place

/** What the agents' tools and the page do with commits.
  *
  * @param changed  called with a commit that has become another on the page
  * @param replaced called with the commits that others have taken the place of, each with its successor
  */
final class Commits(bb: BbApi, store: Store, machines: Machines, builds: Builds, settings: SettingsByProject, checks: Checks, changed: (Repo, String) => Unit, replaced: (Repo, Map[String, String]) => Unit)(using ExecutionContext):
  import Commits.inTurn

  /** The lists shown, by the id each was given. */
  private val listed = mutable.LinkedHashMap.empty[String, Listed]

  /** The last tries at new commits by worktree, the latest first, so that the next one needs only what is different. There are several
    * because what was refused as one commit may be made as two.
    */
  private val drafts = mutable.Map.empty[String, List[Draft]]
  private final case class Draft(explanation: Explanation, files: Vector[FileDiff], trailers: Vector[String]):
    def candidate: Candidate = Candidate(Message.of(explanation, Pieces.of(files), trailers), files)

  /** The files each commit changed, for the commits last shown. */
  private val changes = mutable.LinkedHashMap.empty[String, Vector[FileDiff]]

  /** The address of a thread's page. It works from anywhere when bb has remote access, and on this machine otherwise. */
  def pageAddress(thread: String): Future[String] =
    bb.sdk.system.config().toFuture.map { config =>
      val public = config.serverAccess.providers.asInstanceOf[js.Array[js.Dynamic]].iterator
        .filter(p => Dyn.str(p.availability.status) == "available").map(p => Dyn.str(p.availability.serverUrl)).find(_.nonEmpty)
      s"${public.getOrElse(bb.server.loopbackBaseUrl)}/api/v1/plugins/${bb.pluginId}/http/page?thread=$thread"
    }

  def pageAddress(place: Place, sha: String): Future[String] = pageAddress(place.thread).map(atCommit(_, place, sha))

  private def atCommit(page: String, place: Place, sha: String) = s"$page&repo=${place.repo.id}&commit=$sha"

  // Where a thread commits

  /** @param folder where the thread says it is working; its environment's folder otherwise */
  def placeOf(thread: String, folder: Option[String]): Future[Place] =
    for
      environment <- environmentOf(thread)
      machine     <- machineOf(environment)
      start = folder.orElse(environment.map(e => Dyn.str(e.path)).filter(_.nonEmpty)).getOrElse(throw Refused(s"thread $thread has no folder"))
      git   = machines.git(machine, start)
      top    <- git.topFolder
      common <- git.commonFolder
      named = environment.filter(e => Dyn.str(e.path) == top).map(e => Dyn.str(e.mergeBaseBranch)).filter(_.nonEmpty)
      base <- git.first(named.toList ++ Git.MainNames)
    yield
      val place = Place(thread, store.repoOf(common, machine), top, base)
      store.save(place)
      place

  /** The machine a thread works on. */
  def machineOf(thread: String): Future[Option[String]] = environmentOf(thread).flatMap(machineOf)

  private def machineOf(environment: Option[js.Dynamic]): Future[Option[String]] =
    environment.fold(Future.successful(None))(e => machines.named(Dyn.str(e.hostId)))

  private def environmentOf(thread: String): Future[Option[js.Dynamic]] =
    bb.sdk.threads.get(js.Dynamic.literal("threadId" -> thread)).toFuture.flatMap { t =>
      Dyn.str(t.environmentId) match
        case "" => Future.successful(None)
        case id => bb.sdk.environments.get(js.Dynamic.literal("environmentId" -> id)).toFuture.map(Some(_))
    }

  // Committing

  /** Lists the changes staged for a new commit, or those of an existing one.
    *
    * @param amend an existing commit, to list with what is staged folded in
    * @param commit an existing commit, to list as it is
    */
  def list(thread: String, folder: Option[String], amend: Option[String], commit: Option[String]): Future[String] =
    placeOf(thread, folder).flatMap { place =>
      amend.orElse(commit) match
        case Some(revision) => Rewrite.plan(machines.git(place), place.base, revision, fold = amend.isDefined).flatMap(r => showExisting(Listed.Existing(place, amend.isDefined, r)))
        case None =>
          staged(place).flatMap((now, files) =>
            if files.isEmpty then Future.failed(Refused("nothing is staged: stage the changes of one commit with git add, then call this again"))
            else
              val kept = draftFor(place, files).fold("")((_, carried) =>
                s"\n\nThe explanation you gave before is kept. To commit, call ${Tools.AmendName} with only what is different:\n\n${ExplanationUpdate.listing(carried, Pieces.of(files))}"
              )
              settings.of(place.repo, place.base).map(s => show(now, files) + s.releaseNotes.instruction.fold("")("\n\n" + _) + kept)
          )
    }

  private def staged(place: Place): Future[(Listed.Staged, Vector[FileDiff])] =
    val git = machines.git(place)
    for
      base  <- git.resolve("HEAD").map(_.getOrElse(Git.EmptyTree))
      tree  <- git.stagedTree
      files <- git.staged(base)
    yield (Listed.Staged(place, base, tree), files)

  private def show(what: Listed, files: Vector[FileDiff]): String =
    val id = Hash.of(what.toString).take(10)
    listed(id) = what
    if listed.size > 500 then listed -= listed.head._1
    s"changes id: $id\n\n${Pieces.listing(Pieces.of(files))}"

  /** The earlier try that has the most changes in common with what is staged now, and its explanation carried over to that. */
  private def draftFor(place: Place, files: Vector[FileDiff]): Option[(Draft, Carried)] =
    drafts.getOrElse(place.folder, Nil).map(d => d -> ExplanationUpdate.carry(d.explanation, Pieces.of(d.files), Pieces.of(files)))
      .filter(_._2.explanation.ideas.nonEmpty).maxByOption(_._2.explanation.ideas.map(_.changes.length).sum)

  private def showExisting(what: Listed.Existing): Future[String] =
    for
      files   <- Rewrite.changes(machines.git(what.place), what.rewrite)
      carried <- carriedOver(what, files)
      project <- settings.of(what.place.repo, what.place.base)
    yield
      val target = what.rewrite.target
      val fold   = if what.rewrite.changesCode then ", with what is staged folded in" else ""
      val explanation = carried match
        case Some(c) => s"Its explanation, of which ${Tools.AmendName} changes only what you give it:\n\n${ExplanationUpdate.listing(c, Pieces.of(files))}"
        case None    => s"It has no explanation yet. Give it one with ${Tools.CommitName}, which leaves the commit's message as it is.${project.releaseNotes.instruction.fold("")("\n\n" + _)}"
      s"Commit ${target.sha.take(10)}, \"${target.subject}\"$fold.\n${show(what, files)}\n\n$explanation"

  /** The commit's explanation, taken over to what the commit has become. */
  private def carriedOver(what: Listed.Existing, files: Vector[FileDiff]): Future[Option[Carried]] =
    store.explanation(what.place.repo, what.rewrite.target.sha) match
      case None => Future.successful(None)
      case Some(explanation) =>
        changesOf(what.place.repo, what.rewrite.target.sha).map(before => Some(ExplanationUpdate.carry(explanation, Pieces.of(before), Pieces.of(files))))

  /** What the list `id` showed. Refuses release notes, if there are any to look at, that aren't as the project wants them. */
  private def listedIfNotesFit(id: String, releaseNotes: Option[String]): Future[Listed] =
    listed.get(id).fold(Future.failed(Refused(s"there is no list of changes with the id $id: list them again"))) { shown =>
      settings.of(shown.place.repo, shown.place.base).map { project =>
        releaseNotes.flatMap(project.releaseNotes.problemWith).foreach(problem => throw Refused(refusal(Vector(problem))))
        shown
      }
    }

  /** Commits what the list `id` showed, or explains the commit it showed anew, and says how that went. */
  def commit(id: String, input: ExplanationInput, trailers: Vector[String], disagree: Vector[Disagreement]): Future[String] =
    listedIfNotesFit(id, Some(input.releaseNotes)).flatMap {
      case shown: Listed.Existing => change(shown, Option.when(trailers.nonEmpty)(trailers), touchesMessage = false, disagree)(_ => input)
      case shown: Listed.Staged   => commitStaged(id, shown, _ => input, _ => trailers, disagree)
    }

  /** @param input    makes the explanation, given what is staged
    * @param trailers makes the message's last lines, given what is staged
    */
  private def commitStaged(
      id: String,
      shown: Listed.Staged,
      input: Vector[FileDiff] => ExplanationInput,
      trailers: Vector[FileDiff] => Vector[String],
      disagree: Vector[Disagreement]
  ): Future[String] =
    val Listed.Staged(place, base, tree) = shown
    val git                              = machines.git(place)
    def stagedFiles = staged(place).map { (now, files) =>
      if now == shown then files else throw Refused(s"nothing was committed, because what is staged has changed since that list. It is now:\n\n${show(now, files)}")
    }
    for
      files <- stagedFiles
      before = draftFor(place, files).map(_._1.candidate)
      draft  = Draft(explained(input(files), files), files, trailers(files))
      _      = drafts(place.folder) = (draft :: drafts.getOrElse(place.folder, Nil)).take(3)
      explanation = draft.explanation
      problems <- checks.ask(place, draft.candidate, before, onlyChanged = false, disagree)(
        git.commitTree(tree, if base == Git.EmptyTree then Nil else List(base), draft.candidate.message, None)
      )
      _ = if problems.nonEmpty then throw Refused(
        s"nothing was committed, because the checks found this:\n\n${Checks.listing(problems)}\n\nFix what is right: stage the fix, call ${Tools.ListName}, " +
          s"then ${Tools.AmendName} with only what is different. If one is wrong, or fixing it isn't worth it, say why in disagree; the user will see that. " +
          s"If nothing has to be fixed, call ${Tools.AmendName} with the id $id and disagree. The rest of your explanation is kept."
      )
      page <- pageAddress(place.thread)
      _    <- stagedFiles
      _    <- git.commit(draft.candidate.message)
      sha  <- git.resolve("HEAD").map(_.getOrElse(throw Refused("git committed nothing")))
      info <- git.info(sha)
      made <- git.treeOf(sha)
    yield
      store.save(place.repo, sha, place.thread, info.message, explanation)
      // A try with more in it than was committed now may be divided over several commits. The others are most likely earlier forms of this one.
      drafts(place.folder) = drafts(place.folder).filter(d => Pieces.of(d.files).length > Pieces.of(files).length)
      builds.request(place, sha)
      changed(place.repo, sha)
      val hooks = if made == tree then "" else " A commit hook changed what was committed, so parts of it may show on the page as not explained."
      s"Committed ${sha.take(10)}, \"${info.subject}\".$hooks Its page: ${atCommit(page, place, sha)}"

  /** Changes parts of the explanation of the commit the list `id` showed, and the commit itself where it has to. */
  def amend(id: String, update: ExplanationUpdate, trailers: Option[Vector[String]], disagree: Vector[Disagreement]): Future[String] =
    def updated(carried: Carried) = ExplanationUpdate(carried.explanation, update).fold(problems => throw Refused(refusal(problems)), identity)
    listedIfNotesFit(id, update.releaseNotes).flatMap {
      case shown: Listed.Staged =>
        def draft(files: Vector[FileDiff]) = draftFor(shown.place, files).getOrElse(
          throw Refused(s"that list is of a new commit: make it with ${Tools.CommitName}, or list an existing one with amend")
        )
        commitStaged(id, shown, files => updated(draft(files)._2), files => trailers.getOrElse(draft(files)._1.trailers), disagree)
      case shown: Listed.Existing =>
        val inMessage = List(update.summary, update.problem, update.solution, update.releaseNotes).exists(_.isDefined) ||
          update.ideas.exists(_.short.isDefined) || trailers.isDefined
        change(shown, trailers, inMessage, disagree) {
          case None          => throw Refused(s"commit ${shown.rewrite.target.sha.take(10)} has no explanation to change: give it one with ${Tools.CommitName}")
          case Some(carried) => updated(carried)
        }
    }

  /** Gives a commit the explanation that `next` makes of the one it had, with the changes the list showed folded in.
    *
    * @param touchesMessage whether to write the commit's message anew even if it isn't one the plugin wrote
    */
  private def change(shown: Listed.Existing, trailers: Option[Vector[String]], touchesMessage: Boolean, disagree: Vector[Disagreement])(next: Option[Carried] => ExplanationInput): Future[String] =
    val Listed.Existing(place, fold, rewrite) = shown
    val target                                = rewrite.target
    val git                                   = machines.git(place)
    def unchanged: Future[Unit] = Rewrite.plan(git, place.base, target.sha, fold).flatMap(now =>
      if now == rewrite then Future.unit
      else showExisting(Listed.Existing(place, fold, now)).map(list => throw Refused(s"nothing was changed, because the branch or what is staged has changed since that list. It is now:\n\n$list"))
    )
    for
      _     <- if rewrite.changesCode then git("hook", "run", "--ignore-missing", "pre-commit") else Future.successful("")
      _     <- unchanged
      files   <- Rewrite.changes(git, rewrite)
      carried <- carriedOver(shown, files)
      explanation = explained(next(carried), files)
      before   <- changesOf(place.repo, target.sha)
      old      <- git.trailers(target.sha)
      ownsMessage = store.explanation(place.repo, target.sha).exists(e => Message.of(e, Pieces.of(before), old).trim == target.message)
      message = if ownsMessage || touchesMessage then Message.of(explanation, Pieces.of(files), trailers.getOrElse(old)) else target.message + "\n"
      stays = message.trim == target.message && !rewrite.changesCode
      landed <- git.succeeds("merge-base", "--is-ancestor", target.sha, place.base)
      _ = if landed && !stays then throw Refused(s"commit ${target.sha.take(10)} is already on ${place.base}, so its message can't change; its title, notes and order of ideas can")
      // The first time a commit is explained, what is found in it doesn't stop the author from explaining it.
      earlier = carried.map(_ => Candidate(target.message, before))
      problems <- if landed then Future.successful(Vector.empty) else
        checks.ask(place, Candidate(message, files), earlier, onlyChanged = true, disagree)(
          if stays then Future.successful(target.sha) else git.commitTree(rewrite.tree, target.parents, message, None)
        )
      _ = if problems.nonEmpty && earlier.isDefined then throw Refused(
        s"nothing was changed, because the checks found this:\n\n${Checks.listing(problems)}\n\nFix what is right, stage it and list the commit again. " +
          "If one is wrong, or fixing it isn't worth it, make the same call again with why in disagree; the user will see that."
      )
      page <- pageAddress(place.thread)
      _    <- if stays then Future.unit else unchanged
      made <- if stays then Future.successful(Vector.empty) else Rewrite.carryOut(git, rewrite, message)
    yield
      val sha = made.headOption.fold(target.sha)(_._2)
      store.save(place.repo, sha, place.thread, message.trim, explanation)
      made.zip((rewrite.oldTree == rewrite.tree) +: rewrite.followers.map(_ => !rewrite.changesCode)).foreach { case ((old, now), sameFiles) =>
        store.moveAgentQuestions(place.repo, old.sha, now)
        if now != sha then store.explanation(place.repo, old.sha).foreach(store.save(place.repo, now, place.thread, old.message, _))
        builds.cancelWaiting(place, old.sha)
        val compiled = store.build(place.repo, old.sha).exists(b => b.state == BuildState.Passed || b.state == BuildState.Failed)
        if sameFiles && compiled then store.copyCompiled(place.repo, old.sha, now) else builds.request(place, now)
      }
      if made.nonEmpty then replaced(place.repo, made.map((old, now) => old.sha -> now).toMap) else changed(place.repo, sha)
      val lost  = carried.toVector.flatMap(_.lostNotes)
      val after = if made.length > 1 then s" The ${made.length - 1} after it have new ids too; their content and explanations are kept." else ""
      val notes = if lost.isEmpty then "" else s" These notes are gone, because their line is: ${lost.map(n => s"\"${n.line}\"").mkString(", ")}."
      (if made.isEmpty then s"Updated the explanation of ${sha.take(10)}; the commit is as it was." else s"Commit ${target.sha.take(10)} is now ${sha.take(10)}.$after") +
        s"$notes Its page: ${atCommit(page, place, sha)}" +
        (if problems.isEmpty then "" else s"\n\nThe checks found this in it. Fix or answer it with ${Tools.AmendName}:\n\n${Checks.listing(problems)}")

  private def refusal(problems: Vector[String]) = s"nothing was recorded, because:\n${problems.map(p => s"- $p").mkString("\n")}"

  private def explained(input: ExplanationInput, files: Vector[FileDiff]): Explanation =
    ExplanationInput.resolve(input, Pieces.of(files)).fold(problems => throw Refused(refusal(problems)), identity)

  // Reading commits

  private def changesOf(repo: Repo, sha: String): Future[Vector[FileDiff]] =
    changes.get(sha) match
      case Some(files) => Future.successful(files)
      case None =>
        machines.git(repo).changes(sha).map { files =>
          changes(sha) = files
          if changes.size > 300 then changes -= changes.head._1
          files
        }

  /** The commits the thread has in the place, each with whether it has landed: first those that have, of which it knows only the ones that
    * were made or explained with the tools, then those that haven't, the oldest first.
    */
  def commitsIn(place: Place): Future[Vector[(CommitInfo, Boolean)]] =
    val common = machines.git(place.repo)
    for
      head <- machines.git(place).resolve("HEAD")
      open <- head.fold(Future.successful(Vector.empty[CommitInfo]))(h => common.unlanded(place.base, h))
      made = store.explainedBy(place.thread, place.repo).filterNot(open.map(_.sha).toSet)
      landed <- if made.isEmpty then Future.successful(Vector.empty) else
        common.landed(place.base).map(made.filter)
      infos <- if landed.isEmpty then Future.successful(Vector.empty) else common.infos("--no-walk=unsorted" +: landed*)
    yield infos.map(_ -> true) ++ open.map(_ -> false)

  /** Finds which commit each of these was rebased or amended from, where they have no explanation. They get its explanation, and its
    * questions move to them. Returns those that still have no explanation.
    */
  def reconcile(place: Place, commits: Vector[CommitInfo]): Future[Vector[CommitInfo]] =
    inTurn(commits.filter(c => store.explanation(place.repo, c.sha).isEmpty)) { commit =>
      explanationBefore(place.repo, commit).map {
        case Some((from, explanation)) =>
          store.save(place.repo, commit.sha, place.thread, commit.message, explanation)
          store.moveAgentQuestions(place.repo, from, commit.sha)
          None
        case None => Some(commit)
      }
    }.map(_.flatten)

  /** An earlier form of the commit and its explanation, if that still has a place for every change. */
  private def explanationBefore(repo: Repo, commit: CommitInfo): Future[Option[(String, Explanation)]] =
    val candidates = store.explanationsFor(repo, commit.message)
    if candidates.isEmpty then Future.successful(None)
    else
      changesOf(repo, commit.sha).flatMap { files =>
        val now = Pieces.of(files)
        candidates.find((_, e) => CommitPage.fits(e, now)) match
          case Some(same) => Future.successful(Some(same))
          case None =>
            val (sha, explanation) = candidates.head
            changesOf(repo, sha)
              .map(before => ExplanationInput.resolve(ExplanationUpdate.carry(explanation, Pieces.of(before), now).explanation, now).toOption.map(sha -> _))
              // Git may have thrown the earlier commit away.
              .recover { case _: GitFailed => None }
      }

  /** Called when the thread's turn ends. In each folder it commits in, compiles the last commit if that hasn't been done, and asks the thread
    * to explain the commits made since `since` that it hasn't.
    */
  def turnEnded(thread: String, since: Double): Future[Unit] =
    // The thread's own folder isn't always a repository: it can be one that holds several. And it can be the parent's, whose commits are there.
    val ownPlace = worksInParentsEnvironment(thread).flatMap {
      case true  => Future.successful(Vector.empty)
      case false => placeOf(thread, None).map(Vector(_)).recover { case _: GitFailed | _: Refused => Vector.empty }
    }
    ownPlace.flatMap { own =>
      val others = store.places(thread).filter(p => !own.exists(_.folder == p.folder))
      inTurn(own ++ others)(turnEndedIn(_, since)).map(_ => ())
    }

  private def worksInParentsEnvironment(thread: String): Future[Boolean] =
    def get(id: String) = bb.sdk.threads.get(js.Dynamic.literal("threadId" -> id)).toFuture
    get(thread).flatMap { t =>
      if Dyn.str(t.parentThreadId).isEmpty || Dyn.str(t.environmentId).isEmpty then Future.successful(false)
      else get(Dyn.str(t.parentThreadId)).map(parent => Dyn.str(parent.environmentId) == Dyn.str(t.environmentId))
    }

  private def turnEndedIn(place: Place, since: Double): Future[Unit] =
    for
      commits <- commitsIn(place)
      open = commits.collect { case (c, false) => c }
      left <- reconcile(place, open)
      _    <- open.lastOption.filter(c => store.explanation(place.repo, c.sha).isDefined && !hasResult(place.repo, c.sha)) match
        case Some(last) => machines.git(place).isAt(last.sha).map(at => if at then builds.request(place, last.sha))
        case None       => Future.unit
      owed = left.filter(c => js.Date.parse(c.at) >= since)
      ask  = owed.filter(c => store.ask(place.repo, c.sha))
      // While the thread still owes explanations, it isn't done with the branch.
      _ <- if ask.nonEmpty then tell(place.thread, request(place, ask)) else if owed.isEmpty then checkChangedBranch(place, open) else Future.unit
    yield ()

  def tell(thread: String, text: String): Future[Unit] =
    bb.sdk.threads
      .send(js.Dynamic.literal("threadId" -> thread, "mode" -> "auto", "input" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> text))))
      .toFuture
      .map(_ => ())

  private def series(place: Place, commits: Vector[CommitInfo]): Future[Series] =
    inTurn(commits)(c => changesOf(place.repo, c.sha).map(files => c.sha -> Candidate(c.message, files))).map(Series(_))

  /** The branches that are being checked because a turn ended, by folder and fingerprints. */
  private val beingChecked = mutable.Set.empty[(String, Vector[String])]

  /** Asks the questions about the branch that have no answer for it as it is now, and tells the thread what that finds. */
  private def checkChangedBranch(place: Place, open: Vector[CommitInfo]): Future[Unit] =
    series(place, open).flatMap { branch =>
      val key = place.folder -> branch.fingerprints
      checks.ofBranch(place, branch).flatMap { answers =>
        if answers.forall(_._2.isRight) || beingChecked(key) then Future.unit
        else
          beingChecked += key
          checks.askAboutBranch(place, branch, Vector.empty).flatMap { problems =>
            changed(place.repo, open.last.sha)
            val asked = answers.collect { case (question, Left(_)) => question.name }.toSet
            val found = problems.filter(p => asked(p.questionName))
            if found.isEmpty then Future.unit else tell(place.thread, Commits.aboutBranch(place, found))
          }.andThen(_ => beingChecked -= key)
      }
    }

  /** Asks the questions about the branch that have no answer for it as it is, and says what is still open. */
  def checkBranch(place: Place, disagree: Vector[Disagreement]): Future[String] =
    for
      commits  <- commitsIn(place)
      open = commits.collect { case (c, false) => c }
      branch   <- series(place, open)
      problems <- checks.askAboutBranch(place, branch, disagree)
    yield
      open.lastOption.foreach(c => changed(place.repo, c.sha))
      if open.length < 2 then "There are fewer than two commits that haven't landed, so there is nothing to check about them together."
      else if problems.isEmpty then "The checks found nothing about the branch that is still open."
      else Commits.aboutBranch(place, problems)

  private def hasResult(repo: Repo, sha: String) = store.build(repo, sha).exists(b => b.state != BuildState.Unknown)

  private def request(place: Place, commits: Vector[CommitInfo]) =
    s"""The review page has no explanation of ${if commits.length == 1 then "this commit" else "these commits"}, in ${place.folder}, made without review_commit or changed since:
       |
       |${commits.map(c => s"- ${c.sha.take(10)} ${c.subject}").mkString("\n")}
       |
       |For each, call review_list_changes with its commit and that folder, then review_commit with the id that gives. The commit itself stays as it is.""".stripMargin

  /** Asks the questions that have no answer yet about a commit there already is. */
  def check(place: Place, sha: String): Future[Vector[Problem]] =
    for
      info     <- machines.git(place).info(sha)
      files    <- changesOf(place.repo, sha)
      problems <- checks.ask(place, Candidate(info.message, files), None, onlyChanged = false, Vector.empty)(Future.successful(sha))
    yield
      changed(place.repo, sha)
      problems

  // What the page asks for

  def threadJson(thread: String): Future[ujson.Value] =
    for
      _    <- if store.places(thread).isEmpty then placeOf(thread, None).map(_ => ()).recover { case _: GitFailed | _: Refused => () } else Future.unit
      json <- workJson(thread)
    yield json

  /** The commits of the thread and its sub-threads that haven't landed, each with how much is open about it.
    *
    * Unlike `threadJson`, this doesn't start to follow the folder of a thread that works outside a worktree, since that can be the user's own checkout.
    */
  def unlandedJson(thread: String): Future[ujson.Value] =
    for
      own  <- bb.sdk.threads.get(js.Dynamic.literal("threadId" -> thread)).toFuture
      _    <- placeOwnWorktree(own)
      json <- workJson(thread)
    yield
      val commits = json("commits").arr.toVector.filterNot(c => c("landed").bool).map { c =>
        val open = c("keys").arr.toSet -- c("ticked").arr
        ujson.Obj(
          "repoId"     -> c("repo"),
          "sha"        -> c("sha"),
          "subject"    -> c("subject"),
          "unapproved" -> open.size,
          "concerns"   -> c("concerns").arr.count(open),
          "questions"  -> c("questions"),
          "problems"   -> c("problems"),
          "build"      -> c("build")
        )
      }
      ujson.Obj("commits" -> commits, "subThreadEnvironments" -> json("subThreadEnvironments"), "missing" -> json("missing"))

  private def workJson(thread: String): Future[ujson.Value] =
    for
      children <- subThreads(thread)
      _        <- inTurn(children)(placeOwnWorktree)
      places = (thread +: children.map(t => Dyn.str(t.id))).flatMap(store.places).distinctBy(p => (p.repo, p.folder))
      title <- bb.sdk.threads.get(js.Dynamic.literal("threadId" -> thread)).toFuture.map(t => Dyn.str(t.title)).recover { case _ => thread }
      lists <- inTurn(places) { place =>
        (for
          commits <- commitsIn(place)
          unlanded = commits.collect { case (c, false) => c }
          _       <- reconcile(place, unlanded)
          // The worktree can be gone.
          branch  <- machines.git(place)("branch", "--show-current").map(_.trim).recover { case _: GitFailed => "" }
          open    <- series(place, unlanded)
          found   <- checks.countOpenProblems(place, open).recover { case _: Refused => Map.empty }
          entries <- inTurn(commits)((commit, landed) => entry(place, branch, commit, landed, found.getOrElse(commit.sha, 0)))
          checked <- checks.ofBranch(place, open).map(answersJson(_)).recover { case _: Refused => ujson.Arr() }
        yield (entries, place.folder -> checked)).map(Right(_)).recover { case e: MachineFailed => Left(s"${place.repo.name}: ${e.getMessage}") }
      }
    yield ujson.Obj("thread" -> thread, "title" -> title, "subThreadEnvironments" -> children.map(t => Dyn.str(t.environmentId)).filter(_.nonEmpty).distinct, "subThreads" -> ujson.Obj.from(children.map(t => Dyn.str(t.id) -> ujson.Str(Dyn.str(t.title)))), "commits" -> lists.collect { case Right((entries, _)) => entries }.flatten, "branchChecks" -> ujson.Obj.from(lists.collect { case Right((_, checked)) => checked }), "missing" -> lists.collect { case Left(why) => why })

  def pageOf(repo: Repo, sha: String): Future[CommitPage] = changesOf(repo, sha).map(CommitPage.of(_, store.explanation(repo, sha)))

  /** The threads started by `thread`, and by those, at any depth. */
  private def subThreads(thread: String): Future[Vector[js.Dynamic]] =
    inTurn(Vector(false, true))(archived =>
      bb.sdk.threads.list(js.Dynamic.literal("parentThreadId" -> thread, "archived" -> archived, "limit" -> 200)).toFuture.map(_.asInstanceOf[js.Array[js.Dynamic]].toVector)
    ).map(_.flatten).flatMap(children => inTurn(children)(t => subThreads(Dyn.str(t.id)).map(t +: _)).map(_.flatten))

  /** Saves the worktree of a thread's environment as a place where it commits, unless that folder already is one, of any thread. Does nothing for
    * an environment that isn't a worktree.
    */
  private def placeOwnWorktree(thread: js.Dynamic): Future[Unit] =
    val id = Dyn.str(thread.id)
    environmentOf(id).flatMap {
      // An environment that has been destroyed still says it is a worktree, but has no folder.
      case Some(e) if js.DynamicImplicits.truthValue(e.isWorktree) && Dyn.str(e.path).nonEmpty =>
        machineOf(Some(e)).flatMap { machine =>
          if store.allPlaces.exists(p => p.repo.machine == machine && p.folder == Dyn.str(e.path)) then Future.unit
          // Its folder can be gone, and its machine away.
          else placeOf(id, None).map(_ => ()).recover { case _: GitFailed | _: MachineFailed => () }
        }
      case _ => Future.unit
    }

  private def entry(place: Place, branch: String, commit: CommitInfo, landed: Boolean, problems: Int): Future[ujson.Value] =
    pageOf(place.repo, commit.sha).map { page =>
      val keys = CommitPage.messageKey(commit.message) +: page.tickKeys
      ujson.Obj(
        "repo"      -> place.repo.id,
        "repoName"  -> place.repo.name,
        "folder"    -> place.folder,
        "branch"    -> branch,
        "thread"    -> place.thread,
        "sha"       -> commit.sha,
        "subject"   -> commit.subject,
        "landed"    -> landed,
        "merge"     -> (commit.parents.length > 1),
        "explained" -> page.explained,
        "keys"      -> keys,
        "ticked"    -> store.ticked(place.repo, keys).toVector,
        "concerns"  -> store.concerns(place.repo, keys).map(_.key),
        "questions" -> store.agentQuestions(place.repo, commit.sha).count(_._2.answer.isEmpty),
        "beforeLanding" -> store.explanation(place.repo, commit.sha).flatMap(_.beforeLanding).getOrElse(""),
        "problems"  -> problems,
        "build"     -> store.build(place.repo, commit.sha).fold(ujson.Null)(b => ujson.Str(b.state.name))
      )
    }

  def commitJson(repo: Repo, sha: String): Future[ujson.Value] =
    for
      info     <- machines.git(repo).info(sha)
      trailers <- machines.git(repo).trailers(sha)
      files    <- changesOf(repo, sha)
      checked  <- checksJson(repo, Candidate(info.message, files))
    yield
      val explanation = store.explanation(repo, sha)
      val page        = CommitPage.of(files, explanation)
      val key         = CommitPage.messageKey(info.message)
      /** The names on the lines of the diff that `number` gives a number, by path and line, as they are in the commit `in`. */
      def namesOf(in: String, number: Row => Option[Int]) = ujson.Obj.from(files.map { f =>
        val lines = f.hunks.flatMap(_.rows).flatMap(number).map(_ - 1).toSet
        f.path -> ujson.Obj.from(store.names(repo, in, f.path).filter(o => lines(o.line)).groupBy(_.line).map((line, on) => (line + 1).toString -> links(on)))
      })
      val rows = files.flatMap(_.hunks).flatMap(_.rows)
      ujson.Obj(
        "sha"           -> info.sha,
        "author"        -> info.author,
        "at"            -> info.at,
        "message"       -> info.message,
        "messageKey"    -> key,
        "added"         -> rows.count(_.kind == RowKind.Added),
        "removed"       -> rows.count(_.kind == RowKind.Removed),
        "problem"       -> explanation.fold("")(_.problem),
        "solution"      -> explanation.fold("")(_.solution),
        "beforeLanding" -> explanation.flatMap(_.beforeLanding).getOrElse(""),
        "releaseNotes"  -> explanation.flatMap(_.releaseNotes).getOrElse(""),
        "trailers"      -> trailers.filterNot(_.toLowerCase.startsWith("co-authored-by:")),
        "page"          -> writeJs(page),
        "concerns"      -> store.concerns(repo, key +: page.tickKeys).map(writeJs(_)),
        "questions"     -> store.agentQuestions(repo, sha).map((id, q) => ujson.Obj("id" -> id, "question" -> writeJs(q))),
        "names"         -> namesOf(sha, _.now),
        // A removed line is code of the commit before.
        "parent"      -> info.parents.headOption.fold(ujson.Null)(ujson.Str(_)),
        "parentNames" -> info.parents.headOption.fold(ujson.Obj())(namesOf(_, r => if r.kind == RowKind.Removed then r.old else None)),
        "ticked"        -> store.ticked(repo, key +: page.tickKeys).toVector,
        "build"         -> buildJson(repo, sha),
        "checks"        -> checked
      )

  private def checksJson(repo: Repo, commit: Candidate): Future[ujson.Value] =
    val base = store.allPlaces.find(_.repo == repo).fold("HEAD")(_.base)
    checks.of(repo, base, commit).map(answersJson).recover { case e: Refused => ujson.Arr(ujson.Obj("name" -> ProjectSettings.FileName, "title" -> "Which questions?", "verdict" -> "none", "why" -> e.getMessage)) }

  private def answersJson(all: Vector[(Question, Either[Option[String], Answer])]): ujson.Value =
    ujson.Arr.from(all.map { (question, answer) =>
      val about = ujson.Obj("name" -> question.name, "title" -> question.title)
      answer match
        case Right(a)  => about("verdict") = a.verdict.toString.toLowerCase; about("by") = a.model; about("problems") = writeJs(a.problems)
        case Left(why) => about("verdict") = "none"; about("why") = why.getOrElse("")
      about
    })

  def buildJson(repo: Repo, sha: String): ujson.Value =
    store.build(repo, sha).fold(ujson.Null) { b =>
      ujson.Obj(
        "state"       -> b.state.name,
        "why"         -> b.why,
        "diagnostics" -> writeJs(b.diagnostics),
        "progress" -> builds.progressOf(repo, sha).fold(ujson.Null)(p =>
          ujson.Obj("problems" -> p.problems, "modules" -> p.modules.map((module, percent) => ujson.Arr(module, percent.fold(ujson.Null)(ujson.Num(_)))))
        )
      )
    }

  /** Each name on a line as [from, until, symbol, kind]. */
  private def links(names: Vector[Occurrence]): ujson.Value =
    ujson.Arr.from(names.sortBy(_.from).map(o => ujson.Arr(o.from, o.until, o.symbol, o.kind)))

  private def fileJson(repo: Repo, sha: String, path: String, text: String): ujson.Value =
    val byLine = store.names(repo, sha, path).groupBy(_.line)
    val lines  = text.stripSuffix("\n").split("\n", -1)
    ujson.Obj("path" -> path, "lines" -> ujson.Arr.from(lines), "names" -> ujson.Arr.from(lines.indices.map(i => links(byLine.getOrElse(i, Vector.empty)))))

  def fileJson(repo: Repo, sha: String, path: String): Future[ujson.Value] =
    machines.git(repo).texts(sha, List(path)).map(_.get(path).fold(throw Refused(s"$path isn't in the commit"))(fileJson(repo, sha, path, _)))

  def symbolJson(repo: Repo, sha: String, symbol: String): Future[ujson.Value] =
    val mentions        = store.mentions(repo, sha, symbol)
    val (defined, uses) = mentions.partition(_.occurrence.defines)
    machines.git(repo).texts(sha, mentions.map(_.path).distinct).map { texts =>
      val lines = texts.view.mapValues(_.split("\n", -1)).toMap
      ujson.Obj(
        "symbol" -> symbol,
        "name"   -> Symbols.readable(symbol),
        "kind"   -> mentions.headOption.fold("")(_.occurrence.kind),
        "definition" -> defined.headOption.fold(ujson.Null)(d =>
          ujson.Obj("line" -> d.occurrence.line, "file" -> fileJson(repo, sha, d.path, texts(d.path)))
        ),
        "files" -> (if symbol.endsWith("/") then store.filesIn(repo, sha, symbol) else Vector.empty[String]),
        "uses" -> ujson.Arr.from(uses.distinctBy(u => (u.path, u.occurrence.line)).map(u =>
          ujson.Arr(u.path, u.occurrence.line, lines(u.path)(u.occurrence.line).trim)
        ))
      )
    }

  /** The threads that have commits that haven't landed, whether or not they were made with the tools, and the names of the machines that
    * couldn't be asked.
    */
  def threadsJson(): Future[ujson.Value] =
    for
      threads      <- Commits.allPages(bb.sdk.threads.list(_), "archived" -> false)
      environments <- Commits.allPages(bb.sdk.environments.list(_))
      projects     <- Commits.projectNames(bb)
      hosts        <- bb.sdk.hosts.list(js.Dynamic.literal()).toFuture.map(_.asInstanceOf[js.Array[js.Dynamic]].toVector)
      byId  = threads.map(t => Dyn.str(t.id) -> t).toMap
      users = threads.groupBy(t => Dyn.str(t.environmentId))
      ofEnvironments = environments.filter(e => Dyn.str(e.status) == "ready" && js.DynamicImplicits.truthValue(e.isGitRepo)).flatMap { e =>
        // Threads that share a worktree, such as a reviewer with the thread it reviews, have the same commits.
        val sharing = users.getOrElse(Dyn.str(e.id), Vector.empty)
        val first   = sharing.filterNot(t => sharing.exists(_.id == t.parentThreadId)).minByOption(_.createdAt.asInstanceOf[Double])
        first.map(t => (Dyn.str(e.hostId), Dyn.str(t.id), Calls.Worktree(Dyn.str(e.path), Some(Dyn.str(e.mergeBaseBranch)).filter(_.nonEmpty))))
      }
      counted <- Future.sequence(hosts.map { host =>
        machines.named(Dyn.str(host.id)).flatMap { machine =>
          val used = store.allPlaces.filter(p => p.repo.machine == machine && byId.contains(p.thread)).map(p => p.thread -> Calls.Worktree(p.folder, Some(p.base)))
          val all  = (ofEnvironments.collect { case (at, thread, checkout) if at == Dyn.str(host.id) => thread -> checkout } ++ used).distinctBy(_._2.folder)
          machines.call(machine, Calls.countUnlanded, all.map(_._2)).map(counts => Right(all.map(_._1).zip(counts)))
            .recover { case _: MachineFailed => Left(Dyn.str(host.name)) }
        }
      })
    yield
      val open = counted.collect { case Right(found) => found }.flatten.filter(_._2.commits > 0).groupMap(_._1)(_._2)
      def listedAbove(thread: String): Option[String] =
        byId.get(thread).map(t => Dyn.str(t.parentThreadId)).filter(_.nonEmpty).flatMap(parent => if open.contains(parent) then Some(parent) else listedAbove(parent))
      ujson.Obj(
        "away" -> counted.collect { case Left(name) => name },
        "threads" -> ujson.Arr.from(open.toVector.map { (thread, checkouts) =>
          ujson.Obj(
            "thread"  -> thread,
            "title"   -> Dyn.str(byId(thread).title),
            "project" -> projects.getOrElse(Dyn.str(byId(thread).projectId), ""),
            "above"   -> listedAbove(thread).fold(ujson.Null)(ujson.Str(_)),
            "commits" -> checkouts.map(_.commits).sum,
            "last"    -> checkouts.flatMap(_.lastAt).map(js.Date.parse(_)).max
          )
        })
      )

object Commits:
  /** Everything that one of bb's lists has, which gives at most 200 at a time. */
  def allPages(list: js.Any => js.Promise[js.Array[js.Dynamic]], filter: (String, js.Any)*)(using ExecutionContext): Future[Vector[js.Dynamic]] =
    val size = 200
    def from(offset: Int): Future[Vector[js.Dynamic]] =
      list(js.Dictionary(filter ++ Seq("limit" -> size, "offset" -> offset)*)).toFuture.flatMap { page =>
        if page.length < size then Future.successful(page.toVector) else from(offset + size).map(page.toVector ++ _)
      }
    from(0)

  /** The names of bb's projects by id, with that of the personal one. */
  def projectNames(bb: BbApi)(using ExecutionContext): Future[Map[String, String]] =
    bb.sdk.projects.list(js.Dynamic.literal("includePersonal" -> true)).toFuture.map(_.map(p => Dyn.str(p.id) -> Dyn.str(p.name)).toMap)

  private def aboutBranch(place: Place, problems: Vector[Problem]) =
    s"""The checks found this about how the commits in ${place.folder} go together:
       |
       |${Checks.listing(problems)}
       |
       |Fix what is right: reorder, squash or split with git, or move changes with ${Tools.ListName} and ${Tools.AmendName}. If one is wrong, or fixing it isn't worth it, call ${Tools.BranchName} with why in disagree (`bb review branch --disagree ID WHY`); the user will see that.""".stripMargin

  /** One after the other, so that a long branch doesn't start hundreds of processes at once. */
  def inTurn[A, B](items: Vector[A])(work: A => Future[B])(using ExecutionContext): Future[Vector[B]] =
    items.foldLeft(Future.successful(Vector.empty[B]))((done, item) => done.flatMap(d => work(item).map(d :+ _)))
