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
final class Commits(bb: BbApi, store: Store, builds: Builds, changed: (Repo, String) => Unit, replaced: (Repo, Map[String, String]) => Unit)(using ExecutionContext):
  import Commits.inTurn

  /** The lists shown, by the id each was given. */
  private val listed = mutable.LinkedHashMap.empty[String, Listed]

  /** The files each commit changed, for the commits last shown. */
  private val changes = mutable.LinkedHashMap.empty[String, Vector[FileDiff]]

  def pageAddress(place: Place, sha: String): String =
    s"${bb.server.loopbackBaseUrl}/api/v1/plugins/${bb.pluginId}/http/page?thread=${place.thread}&repo=${place.repo.id}&commit=$sha"

  // Where a thread commits

  /** @param folder where the thread says it is working; its environment's folder otherwise */
  def placeOf(thread: String, folder: Option[String]): Future[Place] =
    for
      environment <- environmentOf(thread)
      start = folder.orElse(environment.map(e => Dyn.str(e.path)).filter(_.nonEmpty)).getOrElse(throw Refused(s"thread $thread has no folder"))
      git   = Git(start)
      top    <- git.topFolder
      common <- git.commonFolder
      named = environment.filter(e => Dyn.str(e.path) == top).map(e => Dyn.str(e.mergeBaseBranch)).filter(_.nonEmpty)
      base <- firstBranch(Git(top), named.toList ++ List("master", "main"))
    yield
      val place = Place(thread, store.repoOf(common), top, base)
      store.save(place)
      place

  private def environmentOf(thread: String): Future[Option[js.Dynamic]] =
    bb.sdk.threads.get(js.Dynamic.literal("threadId" -> thread)).toFuture.flatMap { t =>
      Dyn.str(t.environmentId) match
        case "" => Future.successful(None)
        case id => bb.sdk.environments.get(js.Dynamic.literal("environmentId" -> id)).toFuture.map(Some(_))
    }

  private def firstBranch(git: Git, names: List[String]): Future[String] = names match
    case Nil          => Future.successful("HEAD")
    case name :: more => git.resolve(name).flatMap(found => if found.isDefined then Future.successful(name) else firstBranch(git, more))

  // Committing

  /** Lists the changes staged for a new commit, or those of an existing one.
    *
    * @param amend an existing commit, to list with what is staged folded in
    * @param commit an existing commit, to list as it is
    */
  def list(thread: String, folder: Option[String], amend: Option[String], commit: Option[String]): Future[String] =
    placeOf(thread, folder).flatMap { place =>
      amend.orElse(commit) match
        case Some(revision) => Rewrite.plan(Git(place.folder), place.base, revision, fold = amend.isDefined).flatMap(r => showExisting(Listed.Existing(place, amend.isDefined, r)))
        case None =>
          staged(place).flatMap((now, files) =>
            if files.isEmpty then Future.failed(Refused("nothing is staged: stage the changes of one commit with git add, then call this again"))
            else Future.successful(show(now, files))
          )
    }

  private def staged(place: Place): Future[(Listed.Staged, Vector[FileDiff])] =
    val git = Git(place.folder)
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

  private def showExisting(what: Listed.Existing): Future[String] =
    for
      files   <- Rewrite.changes(Git(what.place.folder), what.rewrite)
      carried <- carriedOver(what, files)
    yield
      val target = what.rewrite.target
      val fold   = if what.rewrite.changesCode then ", with what is staged folded in" else ""
      val explanation = carried match
        case Some(c) => s"Its explanation, of which ${Tools.AmendName} changes only what you give it:\n\n${ExplanationUpdate.listing(c, Pieces.of(files))}"
        case None    => s"It has no explanation yet. Give it one with ${Tools.CommitName}, which leaves the commit's message as it is."
      s"Commit ${target.sha.take(10)}, \"${target.subject}\"$fold.\n${show(what, files)}\n\n$explanation"

  /** The commit's explanation, taken over to what the commit has become. */
  private def carriedOver(what: Listed.Existing, files: Vector[FileDiff]): Future[Option[Carried]] =
    store.explanation(what.place.repo, what.rewrite.target.sha) match
      case None => Future.successful(None)
      case Some(explanation) =>
        changesOf(what.place.repo, what.rewrite.target.sha).map(before => Some(ExplanationUpdate.carry(explanation, Pieces.of(before), Pieces.of(files))))

  private def listedAs(id: String): Future[Listed] =
    listed.get(id).fold(Future.failed(Refused(s"there is no list of changes with the id $id: list them again")))(Future.successful)

  /** Commits what the list `id` showed, or explains the commit it showed anew, and says how that went. */
  def commit(id: String, input: ExplanationInput, trailers: Vector[String]): Future[String] =
    listedAs(id).flatMap {
      case shown: Listed.Existing => change(shown, Option.when(trailers.nonEmpty)(trailers), touchesMessage = false)(_ => input)
      case shown @ Listed.Staged(place, _, tree) =>
        val git = Git(place.folder)
        for
          (now, files) <- staged(place)
          _ = if now != shown then throw Refused(s"nothing was committed, because what is staged has changed since that list. It is now:\n\n${show(now, files)}")
          explanation = explained(input, files)
          _    <- git.commit(Message.of(explanation, Pieces.of(files), trailers))
          sha  <- git.resolve("HEAD").map(_.getOrElse(throw Refused("git committed nothing")))
          info <- git.info(sha)
          made <- git.treeOf(sha)
        yield
          store.save(place.repo, sha, place.thread, info.message, explanation)
          builds.request(place, sha)
          changed(place.repo, sha)
          val hooks = if made == tree then "" else " A commit hook changed what was committed, so parts of it may show on the page as not explained."
          s"Committed ${sha.take(10)}, \"${info.subject}\".$hooks Its page: ${pageAddress(place, sha)}"
    }

  /** Changes parts of the explanation of the commit the list `id` showed, and the commit itself where it has to. */
  def amend(id: String, update: ExplanationUpdate, trailers: Option[Vector[String]]): Future[String] =
    listedAs(id).flatMap {
      case _: Listed.Staged => Future.failed(Refused(s"that list is of a new commit: make it with ${Tools.CommitName}, or list an existing one with amend"))
      case shown: Listed.Existing =>
        val inMessage = List(update.summary, update.problem, update.solution, update.beforeLanding, update.releaseNotes).exists(_.isDefined) ||
          update.ideas.exists(_.short.isDefined) || trailers.isDefined
        change(shown, trailers, inMessage) {
          case None          => throw Refused(s"commit ${shown.rewrite.target.sha.take(10)} has no explanation to change: give it one with ${Tools.CommitName}")
          case Some(carried) => ExplanationUpdate(carried.explanation, update).fold(problems => throw Refused(refusal(problems)), identity)
        }
    }

  /** Gives a commit the explanation that `next` makes of the one it had, with the changes the list showed folded in.
    *
    * @param touchesMessage whether to write the commit's message anew even if it isn't one the plugin wrote
    */
  private def change(shown: Listed.Existing, trailers: Option[Vector[String]], touchesMessage: Boolean)(next: Option[Carried] => ExplanationInput): Future[String] =
    val Listed.Existing(place, fold, rewrite) = shown
    val target                                = rewrite.target
    val git                                   = Git(place.folder)
    for
      _     <- if rewrite.changesCode then git("hook", "run", "--ignore-missing", "pre-commit") else Future.successful("")
      now   <- Rewrite.plan(git, place.base, target.sha, fold)
      _     <- if now == rewrite then Future.unit else
        showExisting(Listed.Existing(place, fold, now)).map(list => throw Refused(s"nothing was changed, because the branch or what is staged has changed since that list. It is now:\n\n$list"))
      files   <- Rewrite.changes(git, rewrite)
      carried <- carriedOver(shown, files)
      explanation = explained(next(carried), files)
      before   <- changesOf(place.repo, target.sha)
      old      <- git.trailers(target.sha)
      ownsMessage = store.explanation(place.repo, target.sha).exists(e => Message.of(e, Pieces.of(before), old).trim == target.message)
      message = if ownsMessage || touchesMessage then Message.of(explanation, Pieces.of(files), trailers.getOrElse(old)) else target.message + "\n"
      made <- if message.trim == target.message && !rewrite.changesCode then Future.successful(Vector.empty) else
        // A list of a commit as it is can also be of one that has landed.
        git.succeeds("merge-base", "--is-ancestor", target.sha, place.base).flatMap(landed =>
          if landed then Future.failed(Refused(s"commit ${target.sha.take(10)} is already on ${place.base}, so its message can't change; its title, notes and order of ideas can"))
          else Rewrite.carryOut(git, rewrite, message)
        )
    yield
      val sha = made.headOption.fold(target.sha)(_._2)
      store.save(place.repo, sha, place.thread, message.trim, explanation)
      made.zip((rewrite.oldTree == rewrite.tree) +: rewrite.followers.map(_ => !rewrite.changesCode)).foreach { case ((old, now), sameFiles) =>
        if now != sha then store.explanation(place.repo, old.sha).foreach(store.save(place.repo, now, place.thread, old.message, _))
        if sameFiles && store.build(place.repo, old.sha).exists(_.state != BuildState.Unknown) then store.copyCompiled(place.repo, old.sha, now) else builds.request(place, now)
      }
      if made.nonEmpty then replaced(place.repo, made.map((old, now) => old.sha -> now).toMap) else changed(place.repo, sha)
      val lost  = carried.toVector.flatMap(_.lostNotes)
      val after = if made.length > 1 then s" The ${made.length - 1} after it have new ids too; their content and explanations are kept." else ""
      val notes = if lost.isEmpty then "" else s" These notes are gone, because their line is: ${lost.map(n => s"\"${n.line}\"").mkString(", ")}."
      (if made.isEmpty then s"Updated the explanation of ${sha.take(10)}; the commit is as it was." else s"Commit ${target.sha.take(10)} is now ${sha.take(10)}.$after") +
        s"$notes Its page: ${pageAddress(place, sha)}"

  private def refusal(problems: Vector[String]) = s"nothing was recorded, because:\n${problems.map(p => s"- $p").mkString("\n")}"

  private def explained(input: ExplanationInput, files: Vector[FileDiff]): Explanation =
    ExplanationInput.resolve(input, Pieces.of(files)).fold(problems => throw Refused(refusal(problems)), identity)

  // Reading commits

  private def changesOf(repo: Repo, sha: String): Future[Vector[FileDiff]] =
    changes.get(sha) match
      case Some(files) => Future.successful(files)
      case None =>
        Git(repo.folder).changes(sha).map { files =>
          changes(sha) = files
          if changes.size > 300 then changes -= changes.head._1
          files
        }

  /** The thread's commits in one place, the oldest first: those not yet on the base branch, after those it explained that already are. */
  def commitsIn(place: Place): Future[Vector[(CommitInfo, Boolean)]] =
    val common = Git(place.repo.folder)
    for
      head <- if Fs.existsSync(place.folder) then Git(place.folder).resolve("HEAD") else Future.successful(None)
      open <- head.fold(Future.successful(Vector.empty[CommitInfo]))(h => common.infos("--reverse", "--max-count=300", s"${place.base}..$h"))
      made = store.explainedBy(place.thread, place.repo).filterNot(open.map(_.sha).toSet)
      landed <- if made.isEmpty then Future.successful(Vector.empty) else
        common("rev-list", "--max-count=5000", place.base).map(_.linesIterator.toSet).map(made.filter)
      infos <- if landed.isEmpty then Future.successful(Vector.empty) else common.infos("--no-walk=unsorted" +: landed*)
    yield infos.map(_ -> true) ++ open.map(_ -> false)

  /** Gives the thread's commits that the tools didn't make the explanation of the commit they were rebased or amended from. Returns those that
    * still have none.
    */
  def reconcile(place: Place, commits: Vector[CommitInfo]): Future[Vector[CommitInfo]] =
    inTurn(commits.filter(c => store.explanation(place.repo, c.sha).isEmpty)) { commit =>
      explanationBefore(place.repo, commit).map {
        case Some(explanation) =>
          store.save(place.repo, commit.sha, place.thread, commit.message, explanation)
          None
        case None => Some(commit)
      }
    }.map(_.flatten)

  /** The explanation of an earlier form of the commit, if it still has a place for every change. */
  private def explanationBefore(repo: Repo, commit: CommitInfo): Future[Option[Explanation]] =
    val candidates = store.explanationsFor(repo, commit.message)
    if candidates.isEmpty then Future.successful(None)
    else
      changesOf(repo, commit.sha).flatMap { files =>
        val now = Pieces.of(files)
        candidates.collectFirst { case (_, e) if CommitPage.fits(e, now) => e } match
          case Some(same) => Future.successful(Some(same))
          case None =>
            val (sha, explanation) = candidates.head
            changesOf(repo, sha)
              .map(before => ExplanationInput.resolve(ExplanationUpdate.carry(explanation, Pieces.of(before), now).explanation, now).toOption)
              // Git may have thrown the earlier commit away.
              .recover { case _: GitFailed => None }
      }

  /** Called when the thread's turn ends: compiles its last commit if that hasn't been done, and asks it to explain the commits made since
    * `since` that it hasn't.
    */
  def turnEnded(thread: String, since: Double): Future[Unit] =
    placeOf(thread, None).flatMap { place =>
      for
        commits <- commitsIn(place)
        open = commits.collect { case (c, false) => c }
        left <- reconcile(place, open)
        _    <- open.lastOption.filter(c => store.explanation(place.repo, c.sha).isDefined && !hasResult(place.repo, c.sha)) match
          case Some(last) => Git(place.folder).isAt(last.sha).map(at => if at then builds.request(place, last.sha))
          case None       => Future.unit
        ask = left.filter(c => js.Date.parse(c.at) >= since).filter(c => store.ask(place.repo, c.sha))
        _ <- if ask.isEmpty then Future.unit else
          bb.sdk.threads
            .send(js.Dynamic.literal("threadId" -> thread, "mode" -> "auto", "input" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> request(ask)))))
            .toFuture
            .map(_ => ())
      yield ()
    }

  private def hasResult(repo: Repo, sha: String) = store.build(repo, sha).exists(b => b.state != BuildState.Unknown)

  private def request(commits: Vector[CommitInfo]) =
    s"""The review page has no explanation of ${if commits.length == 1 then "this commit" else "these commits"}, made without review_commit or changed since:
       |
       |${commits.map(c => s"- ${c.sha.take(10)} ${c.subject}").mkString("\n")}
       |
       |For each, call review_list_changes with its commit, then review_commit with the id that gives. The commit itself stays as it is.""".stripMargin

  // What the page asks for

  def threadJson(thread: String): Future[ujson.Value] =
    for
      _ <- if store.places(thread).isEmpty then placeOf(thread, None).map(_ => ()) else Future.unit
      places = store.places(thread)
      title <- bb.sdk.threads.get(js.Dynamic.literal("threadId" -> thread)).toFuture.map(t => Dyn.str(t.title)).recover { case _ => thread }
      lists <- inTurn(places) { place =>
        commitsIn(place).flatMap { commits =>
          reconcile(place, commits.collect { case (c, false) => c }).flatMap(_ => inTurn(commits)((commit, landed) => entry(place, commit, landed)))
        }
      }
    yield ujson.Obj("thread" -> thread, "title" -> title, "commits" -> lists.flatten)

  def pageOf(repo: Repo, sha: String): Future[CommitPage] = changesOf(repo, sha).map(CommitPage.of(_, store.explanation(repo, sha)))

  private def entry(place: Place, commit: CommitInfo, landed: Boolean): Future[ujson.Value] =
    pageOf(place.repo, commit.sha).map { page =>
      val keys = CommitPage.messageKey(commit.message) +: page.tickKeys
      ujson.Obj(
        "repo"      -> place.repo.id,
        "sha"       -> commit.sha,
        "subject"   -> commit.subject,
        "landed"    -> landed,
        "merge"     -> (commit.parents.length > 1),
        "explained" -> page.explained,
        "keys"      -> keys,
        "ticked"    -> store.ticked(place.repo, keys).toVector,
        "build"     -> store.build(place.repo, commit.sha).fold(ujson.Null)(b => ujson.Str(b.state.name))
      )
    }

  def commitJson(repo: Repo, sha: String): Future[ujson.Value] =
    for
      info  <- Git(repo.folder).info(sha)
      files <- changesOf(repo, sha)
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
        "page"          -> writeJs(page),
        "names"         -> namesOf(sha, _.now),
        // A removed line is code of the commit before.
        "parent"      -> info.parents.headOption.fold(ujson.Null)(ujson.Str(_)),
        "parentNames" -> info.parents.headOption.fold(ujson.Obj())(namesOf(_, r => if r.kind == RowKind.Removed then r.old else None)),
        "ticked"        -> store.ticked(repo, key +: page.tickKeys).toVector,
        "build"         -> buildJson(repo, sha)
      )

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
    Git(repo.folder).texts(sha, List(path)).map(_.get(path).fold(throw Refused(s"$path isn't in the commit"))(fileJson(repo, sha, path, _)))

  def symbolJson(repo: Repo, sha: String, symbol: String): Future[ujson.Value] =
    val mentions        = store.mentions(repo, sha, symbol)
    val (defined, uses) = mentions.partition(_.occurrence.defines)
    Git(repo.folder).texts(sha, mentions.map(_.path).distinct).map { texts =>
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

  /** The threads that have commits the plugin knows, the latest first. */
  def threadsJson(): Future[ujson.Value] =
    inTurn(store.allPlaces.groupBy(_.thread).toVector.sortBy((thread, _) => store.allPlaces.indexWhere(_.thread == thread)).take(100)) { (thread, places) =>
      bb.sdk.threads.get(js.Dynamic.literal("threadId" -> thread)).toFuture.map(t => Dyn.str(t.title)).recover { case _ => thread }.map(title =>
        ujson.Obj("thread" -> thread, "title" -> title, "folder" -> places.head.repo.folder.stripSuffix("/.git").split('/').last)
      )
    }.map(ujson.Arr.from(_))

object Commits:
  /** One after the other, so that a long branch doesn't start hundreds of processes at once. */
  def inTurn[A, B](items: Vector[A])(work: A => Future[B])(using ExecutionContext): Future[Vector[B]] =
    items.foldLeft(Future.successful(Vector.empty[B]))((done, item) => done.flatMap(d => work(item).map(d :+ _)))
