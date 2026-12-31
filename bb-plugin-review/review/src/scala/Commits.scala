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
  /** @param base what the staged changes were compared to */
  case Staged(place: Place, amend: Boolean, base: String, tree: String)
  case Existing(place: Place, sha: String)

  def place: Place

/** What the agents' tools and the page do with commits. */
final class Commits(bb: BbApi, store: Store, builds: Builds, changed: (Repo, String) => Unit)(using ExecutionContext):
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

  def list(thread: String, folder: Option[String], amend: Boolean, commit: Option[String]): Future[String] =
    placeOf(thread, folder).flatMap { place =>
      commit match
        case Some(revision) =>
          for
            sha   <- Git(place.folder).resolve(revision).map(_.getOrElse(throw Refused(s"there is no commit $revision")))
            files <- changesOf(place.repo, sha)
            info  <- Git(place.folder).info(sha)
          yield s"Commit ${sha.take(10)}, \"${info.subject}\":\n\n" + show(Listed.Existing(place, sha), files)
        case None =>
          staged(place, amend).flatMap((now, files) =>
            if files.isEmpty then Future.failed(Refused("nothing is staged: stage the changes of one commit with git add, then call this again"))
            else Future.successful(show(now, files))
          )
    }

  private def staged(place: Place, amend: Boolean): Future[(Listed.Staged, Vector[FileDiff])] =
    val git = Git(place.folder)
    for
      base  <- git.resolve(if amend then "HEAD^" else "HEAD").map(_.getOrElse(Git.EmptyTree))
      tree  <- git.stagedTree
      files <- git.staged(base)
    yield (Listed.Staged(place, amend, base, tree), files)

  private def show(what: Listed, files: Vector[FileDiff]): String =
    val id = Hash.of(what.toString).take(10)
    listed(id) = what
    if listed.size > 500 then listed -= listed.head._1
    s"changes id: $id\n\n${Pieces.listing(Pieces.of(files))}"

  /** Commits what the list `id` showed, or explains the commit it showed, and says how that went. */
  def commit(id: String, input: ExplanationInput, trailers: Vector[String]): Future[String] =
    listed.get(id) match
      case None => Future.failed(Refused(s"there is no list of changes with the id $id: list them again"))
      case Some(Listed.Existing(place, sha)) =>
        for
          files <- changesOf(place.repo, sha)
          info  <- Git(place.folder).info(sha)
        yield
          store.save(place.repo, sha, place.thread, info.message, explained(input, files))
          changed(place.repo, sha)
          s"Explained ${sha.take(10)}. Its page: ${pageAddress(place, sha)}"
      case Some(shown @ Listed.Staged(place, amend, _, _)) =>
        val git = Git(place.folder)
        for
          (now, files) <- staged(place, amend)
          _ = if now != shown then throw Refused(s"nothing was committed, because what is staged has changed since that list. It is now:\n\n${show(now, files)}")
          explanation = explained(input, files)
          message     = Message.of(explanation, Pieces.of(files), trailers)
          _    <- git.commit(message, amend)
          sha  <- git.resolve("HEAD").map(_.getOrElse(throw Refused("git committed nothing")))
          info <- git.info(sha)
          tree <- git("rev-parse", s"$sha^{tree}").map(_.trim)
        yield
          store.save(place.repo, sha, place.thread, info.message, explanation)
          builds.request(place, sha)
          changed(place.repo, sha)
          val hooks = if tree == shown.tree then "" else " A commit hook changed what was committed, so parts of it may show on the page as not explained."
          s"${if amend then "Amended to" else "Committed"} ${sha.take(10)}, \"${info.subject}\".$hooks Its page: ${pageAddress(place, sha)}"

  private def explained(input: ExplanationInput, files: Vector[FileDiff]): Explanation =
    ExplanationInput.resolve(input, Pieces.of(files)) match
      case Right(explanation) => explanation
      case Left(problems)     => throw Refused(s"nothing was recorded, because:\n${problems.map(p => s"- $p").mkString("\n")}")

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
  private def commitsIn(place: Place): Future[Vector[(CommitInfo, Boolean)]] =
    val common = Git(place.repo.folder)
    for
      head <- if Fs.existsSync(place.folder) then Git(place.folder).resolve("HEAD") else Future.successful(None)
      open <- head.fold(Future.successful(Vector.empty[CommitInfo]))(h => common.infos("--reverse", "--max-count=300", s"${place.base}..$h"))
      made = store.explainedBy(place.thread, place.repo).filterNot(open.map(_.sha).toSet)
      landed <- if made.isEmpty then Future.successful(Vector.empty) else
        common("rev-list", "--max-count=5000", place.base).map(_.linesIterator.toSet).map(made.filter)
      infos <- if landed.isEmpty then Future.successful(Vector.empty) else common.infos("--no-walk=unsorted" +: landed*)
    yield infos.map(_ -> true) ++ open.map(_ -> false)

  /** Gives the thread's commits that the tool didn't make the explanation of the commit they were rebased or amended from. Returns those that
    * still have none.
    */
  private def reconcile(place: Place, commits: Vector[CommitInfo]): Future[Vector[CommitInfo]] =
    commits.filter(c => store.explanation(place.repo, c.sha).isEmpty).foldLeft(Future.successful(Vector.empty[CommitInfo])) { (before, commit) =>
      before.flatMap { left =>
        val candidates = store.explanationsFor(place.repo, commit.message)
        if candidates.isEmpty then Future.successful(left :+ commit)
        else
          changesOf(place.repo, commit.sha).map { files =>
            val pieces = Pieces.of(files)
            candidates.find(CommitPage.fits(_, pieces)) match
              case Some(explanation) =>
                store.save(place.repo, commit.sha, place.thread, commit.message, explanation)
                left
              case None => left :+ commit
          }
      }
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

  /** One after the other, so that a long branch doesn't start hundreds of processes at once. */
  private def inTurn[A, B](items: Vector[A])(work: A => Future[B]): Future[Vector[B]] =
    items.foldLeft(Future.successful(Vector.empty[B]))((done, item) => done.flatMap(d => work(item).map(d :+ _)))

  private def entry(place: Place, commit: CommitInfo, landed: Boolean): Future[ujson.Value] =
    changesOf(place.repo, commit.sha).map { files =>
      val page = CommitPage.of(files, store.explanation(place.repo, commit.sha))
      val keys = CommitPage.messageKey(commit.message) +: page.tickKeys
      ujson.Obj(
        "repo"      -> place.repo.id,
        "sha"       -> commit.sha,
        "subject"   -> commit.subject,
        "landed"    -> landed,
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
