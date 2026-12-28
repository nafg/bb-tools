package subscriptions

import bbplugin.*
import subscriptionscore.*
import subscriptionsource.*
import subscriptionsourcerpc.SourceClient

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

given ExecutionContext = ExecutionContext.parasitic

/** A plugin that checks subjects of the kinds among its event types. This plugin is itself the source for bb threads;
  * the others are plugins that registered the source methods (see `subscriptionsource.SourceMethods`).
  */
trait Source:
  def id: String
  /** The roots of the event types this source produces. */
  def eventTypes(): Future[List[EventType]]
  def resolve(request: ResolveRequest): Future[Resolution]
  def check(request: CheckRequest): Future[CheckResult]

/** Threads, read through bb itself. */
final class ThreadSource(bb: BbApi) extends Source:
  val id = ThreadSource.Id

  private def present(v: js.Dynamic): Option[js.Dynamic] = if js.isUndefined(v) || v == null then None else Some(v)

  def eventTypes(): Future[List[EventType]] = Future.successful(List(ThreadTypes.root))

  def resolve(request: ResolveRequest): Future[Resolution] = Future.successful(ThreadSubject.resolve(request.subject))

  def check(request: CheckRequest): Future[CheckResult] =
    request.previous.map(ThreadWatch.decode) match
      case Some(Left(e)) => Future.failed(IllegalStateException(e))
      case stored =>
        val previous = stored.flatMap(_.toOption)
        bb.sdk.threads.get(js.Dynamic.literal("threadId" -> request.subject)).toFuture.flatMap { t =>
          val life =
            if present(t.deletedAt).isDefined then ThreadLife.Deleted
            else if present(t.archivedAt).isDefined then ThreadLife.Archived
            else ThreadLife.Open
          val title = Seq(t.title, t.titleFallback).flatMap(present).map(_.asInstanceOf[String]).find(_.nonEmpty)
            .getOrElse("(untitled)")
          // The last reply is read only once the thread has finished, since only the event of its ending quotes it.
          val reply =
            if life == ThreadLife.Open then Future.successful(None)
            else
              bb.sdk.threads.output(js.Dynamic.literal("threadId" -> request.subject)).toFuture
                .map(o => present(o.output).map(_.asInstanceOf[String]))
          val turns =
            if !Selection(request.types).overlaps(ThreadTypes.turnEnded) then Future.successful((Nil, None))
            else
              previous.flatMap(_.lastTurnEnd) match
                case None => lastTurnEnd(request.subject).map(seq => (Nil, Some(seq)))
                // Once the thread has ended, its folder may be gone.
                case Some(seq) if life != ThreadLife.Open => Future.successful((Nil, Some(seq)))
                case Some(seq) =>
                  // A thread that runs in no environment, such as one whose agent runs on the bb server, works in
                  // the ones it made or attached.
                  val environmentIds = present(t.environmentId) match
                    case Some(id) => List(id.asInstanceOf[String])
                    case None     => present(t.workEnvironmentIds).toList.flatMap(_.asInstanceOf[js.Array[String]])
                  turnsEndedAfter(request.subject, title, environmentIds, seq)
          for
            reply                     <- reply
            (turnsEnded, lastTurnEnd) <- turns
          yield ThreadWatch.check(request.subject, previous.map(_.life), life, title, reply, turnsEnded, lastTurnEnd)
        }

  private def turnBoundaries(query: js.Dynamic): Future[Seq[Turns.Boundary]] =
    bb.sdk.threads.events.list(query).toFuture.map(_.toSeq.flatMap { row =>
      for
        seq <- Dyn.number(row.seq)
        at  <- Dyn.number(row.createdAt)
      yield Turns.Boundary(seq.toLong, at.toLong, ended = Dyn.str(row.`type`) == "turn/completed")
    })

  /** Where in the thread's log its last turn ended; 0 when none has. */
  private def lastTurnEnd(threadId: String): Future[Long] =
    val query = js.Dynamic.literal("threadId" -> threadId, "types" -> js.Array("turn/completed"), "order" -> "desc", "limit" -> "1")
    turnBoundaries(query).map(_.headOption.fold(0L)(_.seq))

  /** The events of the thread's turns that ended after `seq` in its log, and where the last of them ended. */
  private def turnsEndedAfter(
      threadId: String,
      title: String,
      environmentIds: List[String],
      seq: Long
  ): Future[(List[Event], Option[Long])] =
    val query = js.Dynamic.literal("threadId" -> threadId, "types" -> js.Array("turn/started", "turn/completed"), "afterSeq" -> seq.toString)
    turnBoundaries(query).map(Turns.finished).flatMap {
      case Nil => Future.successful((Nil, Some(seq)))
      case _ if environmentIds.isEmpty => Future.failed(IllegalStateException("the thread doesn't work in a folder"))
      case turns =>
        val folders = Future.traverse(environmentIds) { id =>
          for
            folder    <- EnvironmentFolder.of(bb, id)
            changes   <- folder.lastChanges()
            branchLog <- folder.branchLog()
          yield (folder.path, changes, BranchLog.moves(branchLog))
        }
        folders.map { folders =>
          def time(at: Long) = new js.Date(at.toDouble).toISOString()
          val events = turns.map { turn =>
            val changed = folders.map { (folder, changes, moves) =>
              val modified = changes.collect { case (path, at) if at >= turn.startedAt && at <= turn.endedAt => path }
              // Git logs moves to the second.
              val moved = moves.filter(m => m.at >= turn.startedAt / 1000 && m.at <= turn.endedAt / 1000)
              FolderChanges(folder, modified.toList, moved)
            }
            ThreadWatch.turnEnded(threadId, title, time(turn.startedAt), time(turn.endedAt), changed)
          }
          (events, Some(turns.last.endSeq))
        }
    }

object ThreadSource:
  /** The source id stored for thread subscriptions: this plugin's own. */
  val Id = "subscriptions"

/** Another plugin's source, called through its registered methods. */
final class RemoteSource(client: SourceClient) extends Source:
  def id                                                = client.pluginId
  def eventTypes(): Future[List[EventType]]             = client.eventTypes()
  def resolve(request: ResolveRequest): Future[Resolution] = client.resolve(request)
  def check(request: CheckRequest): Future[CheckResult] = client.check(request)

/** Every source's event types, with the source each root belongs to. `missing` says which sources' types are left out,
  * and why.
  */
final class Catalogued(val catalog: Catalog, owners: Map[String, Source], missing: List[String]):
  /** What to add to a message that depends on every source's types, when some are left out. */
  def caveat: String =
    if missing.isEmpty then "" else s" (Some event types are missing: ${missing.mkString("; ")}.)"

  /** The source of `selection`'s types, the kind of subject they belong to, and the selection normalized; or why
    * there is none.
    */
  def select(selection: Selection): Either[String, (Source, EventType, Selection)] =
    val normalized = selection.normalized
    catalog.validate(normalized).left.map(_ + caveat).flatMap { kind =>
      catalog.lineage(kind.name).lastOption.flatMap(root => owners.get(root.name)) match
        case Some(source) => Right((source, kind, normalized))
        case None         => Left(s"no installed source produces ${kind.name}")
    }

/** Every source: the built-in one for threads, and each installed plugin that registered as a source. */
final class Sources(bb: BbApi):
  private val threads = ThreadSource(bb)

  def all(): Future[List[Source]] = SourceClient.discover(bb).map(clients => threads :: clients.map(RemoteSource(_)))

  /** The source a stored subscription names. Fails, with that plugin named, when it isn't installed and enabled. */
  def byId(id: String): Future[Source] =
    if id == ThreadSource.Id then Future.successful(threads)
    else
      all().flatMap(_.find(_.id == id) match
        case Some(s) => Future.successful(s)
        case None    => Future.failed(IllegalStateException(s"the $id plugin, which checks this subject, isn't installed and enabled"))
      )

  def catalog(): Future[Catalogued] =
    all().flatMap { sources =>
      Future.traverse(sources) { s =>
        s.eventTypes().map(types => Right(s -> types)).recover { case e => Left(s"${s.id}: ${e.getMessage}") }
      }
    }.map { answers =>
      val published = answers.collect { case Right((source, roots)) => roots.map(source -> _) }.flatten
      // A root stays with the first source that publishes it, so another can't take over its subscriptions.
      val kept   = published.distinctBy((_, root) => root.name)
      val owners = kept.map((source, root) => root.name -> source).toMap
      val clashes = published.filterNot(kept.contains).map { (source, root) =>
        s"${source.id} also publishes ${root.name}, which is ${owners(root.name).id}'s"
      }
      Catalogued(Catalog(kept.map(_._2)), owners, answers.collect { case Left(e) => e } ++ clashes)
    }

/** Checks every active subscription and tells each thread what happened since it last heard. */
final class Poller(bb: BbApi, store: Store, sources: Sources):
  private var running = false
  private var runs    = 0

  /** Sources read some things only when something else changed (a forge reads reviews and comments only when the
    * request's updated time changes). Every this many runs they're asked to read everything, in case a change
    * slipped past that trigger.
    */
  private val ForceEvery = 15

  def pollAll(): Future[Unit] =
    if running then Future.unit
    else
      running = true
      runs += 1
      val force = runs % ForceEvery == 0
      // Future.apply catches a synchronous throw, so the guard is always reset.
      Future(store.active())
        .flatMap(subscriptions => subscriptions.foldLeft(Future.unit)((prev, s) => prev.flatMap(_ => pollOne(s, force))))
        .andThen(_ => running = false)

  private def send(threadId: String, text: String): Future[Unit] =
    bb.sdk.threads
      .send(
        js.Dynamic.literal(
          "threadId" -> threadId,
          "mode"     -> "auto",
          "input"    -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> text))
        )
      )
      .toFuture
      .map(_ => ())

  private def isArchived(threadId: String): Future[Boolean] =
    bb.sdk.threads.get(js.Dynamic.literal("threadId" -> threadId)).toFuture.map { t =>
      val archivedAt = t.archivedAt
      !js.isUndefined(archivedAt) && archivedAt != null
    }

  private val RetryDelayMs = 5000

  private def delay(ms: Int): Future[Unit] =
    val p = scala.concurrent.Promise[Unit]()
    val _ = js.timers.setTimeout(ms.toDouble)(p.success(()))
    p.future

  /** Checks the subject, trying once more a few seconds later if the first attempt fails. Sources fail now and then
    * for a moment (a timeout, a server error), and a thread shouldn't hear about a failure the next attempt doesn't
    * repeat.
    */
  private def checkWithRetry(s: Subscription, force: Boolean): Future[CheckResult] =
    val request = CheckRequest(s.kind, s.subject, s.selection.types, Some(s.state), force)
    def attempt() = sources.byId(s.source).flatMap(_.check(request))
    attempt().recoverWith { case first =>
      bb.log.warn(s"subscription #${s.id}: check failed, retrying once: ${first.getMessage}")
      delay(RetryDelayMs).flatMap(_ => attempt())
    }

  /** An archived thread's subscriptions end. The archive event normally ends them; this catches a thread archived
    * while the plugin wasn't running.
    */
  private def pollOne(s: Subscription, force: Boolean): Future[Unit] =
    isArchived(s.threadId)
      .flatMap { archived =>
        if archived then Future.successful(store.endAllFor(s.threadId))
        else
          checkWithRetry(s, force).transformWith {
            // It ended, such as by being canceled, after this run read the active subscriptions.
            case _ if store.get(s.id).isEmpty => Future.unit
            case scala.util.Success(result)   => report(s, result)
            case scala.util.Failure(e)        => reportCheckError(s, e.getMessage)
          }
      }
      .recover { case e => bb.log.warn(s"subscription #${s.id}: ${e.getMessage}") }

  private def report(s: Subscription, result: CheckResult): Future[Unit] =
    val delivered = Report.delivered(s.selection, s.threadId, result.events)
    val sent      = Report.message(s.id, s.checkError.isDefined, result, delivered, s.prompt).fold(Future.unit)(send(s.threadId, _))
    // Recorded only after delivery, so a failed send is retried on the next check. A reload between sending and
    // recording also means the next check sends the message again: a duplicate is better than a lost message.
    sent.map(_ => store.recordCheck(s.id, result))

  private def reportCheckError(s: Subscription, error: String): Future[Unit] =
    val announce =
      if s.checkError.isDefined then Future.unit
      else
        send(
          s.threadId,
          s"${Report.prefix(s.id)} Checking ${s.label} failed: $error\n" +
            "The subscription stays active. This thread will hear when checking works again."
        )
    announce.map(_ => store.recordCheckError(s.id, error))

/** A subject of a kind, as its source resolved it, with the selection of its event types a thread asked for. */
private final case class Target(
    catalog: Catalog,
    source: Source,
    kind: EventType,
    selection: Selection,
    subject: String,
    label: String
)

/** The actions the agent tools and the CLI share. Each returns the text to show the caller. */
final class Actions(bb: BbApi, store: Store, sources: Sources):
  private def threadTitle(threadId: String): Future[String] =
    bb.sdk.threads.get(js.Dynamic.literal("threadId" -> threadId)).toFuture
      .map { t =>
        Seq(t.title, t.titleFallback)
          .collectFirst { case v if !js.isUndefined(v) && v != null && v.asInstanceOf[String].nonEmpty => v.asInstanceOf[String] }
          .getOrElse("(untitled)")
      }
      .recover { case _ => "(thread not found)" }

  /** `selection` checked against every source's event types, and `subject` as the source of those types resolves it
    * for their kind.
    */
  private def target(selection: Selection, subject: String): Future[Either[String, Target]] =
    sources.catalog().flatMap { catalogued =>
      catalogued.select(selection) match
        case Left(e) => Future.successful(Left(e))
        case Right((source, kind, normalized)) =>
          source.resolve(ResolveRequest(kind.name, subject)).map {
            case Resolution.Invalid(reason)            => Left(reason)
            case Resolution.Resolved(resolved, label) => Right(Target(catalogued.catalog, source, kind, normalized, resolved, label))
          }
    }

  /** The event types every installed source produces, or those at and below `under`. */
  def types(under: Option[String]): Future[Either[String, String]] =
    sources.catalog().map { catalogued =>
      val listed = under.fold(Right(catalogued.catalog.roots))(name => catalogued.catalog.find(name).map(List(_)))
      listed.map(Describe.eventTypes(_) + catalogued.caveat).left.map(_ + catalogued.caveat)
    }

  /** Threads that subscribed to `subject`, of the kind `eventType` is or is below, now or before. Subscribing
    * suggests, but doesn't prove, that a thread is working on it.
    */
  def who(eventType: String, subject: String): Future[Either[String, String]] =
    target(Selection(List(eventType)), subject).flatMap {
      case Left(e) => Future.successful(Left(e))
      case Right(t) =>
        val subscribers = store.subscribersOf(t.kind.name, t.subject)
        if subscribers.isEmpty then Future.successful(Right(s"No thread has subscribed to ${t.label}."))
        else
          Future.traverse(subscribers) { s =>
            threadTitle(s.threadId).map { title =>
              val date   = new js.Date(s.since * 1000.0).toISOString().take(10)
              val status = if s.active then s"subscribed since $date" else s"subscribed on $date, since ended"
              s"@thread:${s.threadId} $title ($status)"
            }
          }.map(lines => Right(s"Threads that subscribed to ${t.label}:\n" + lines.mkString("\n")))
    }

  /** Subscribes `threadId` to the events `selection` names of `subject`. A `prompt` given for a subscription the
    * thread already has replaces that subscription's prompt.
    */
  def add(threadId: String, selection: Selection, subject: String, prompt: Option[String]): Future[Either[String, String]] =
    target(selection, subject).flatMap {
      case Left(e) => Future.successful(Left(e))
      case Right(t)
          if t.kind.name == ThreadTypes.thread && t.subject == threadId &&
            t.selection.types.forall(EventType.covers(ThreadTypes.ended, _)) =>
        Future.successful(Left("A thread can't wait for its own ending."))
      case Right(t) =>
        store.find(threadId, t.kind.name, t.subject, t.selection) match
          case Some(existing) =>
            prompt.foreach(store.setPrompt(existing.id, _))
            val replaced = if prompt.isDefined then " Its messages now come with the new prompt." else ""
            Future.successful(
              Right(
                s"Already subscribed as #${existing.id}. Last known: ${existing.summary.getOrElse("not checked yet")}.$replaced"
              )
            )
          case None =>
            t.source.check(CheckRequest(t.kind.name, t.subject, t.selection.types, None, force = true)).map { first =>
              if first.finished then
                Right(s"${first.label} is already ${first.summary}. Nothing to wait for, so no subscription was made.")
              else
                val id      = store.add(threadId, t.source.id, t.kind.name, t.subject, t.selection, prompt, first)
                val promise = Describe.promise(t.catalog, t.kind, t.selection)
                Right(s"Subscribed as #$id to ${first.label}. Now: ${first.summary}. $promise Checks run every minute.")
            }.recover { case e => Left(s"Could not read ${t.label}: ${e.getMessage}") }
    }

  def list(subscriptions: Seq[Subscription], showThread: Boolean): String =
    if subscriptions.isEmpty then "No active subscriptions."
    else
      subscriptions.map { s =>
        val thread   = if showThread then s" (thread ${s.threadId})" else ""
        val error    = s.checkError.fold("")(e => s" Checking is failing: $e")
        val filtered =
          if s.selection.filters.isEmpty then "" else s" (filtered on ${s.selection.filters.keys.toList.sorted.mkString(", ")})"
        s"#${s.id}$thread ${s.label}: ${s.summary.getOrElse("not checked yet")}.$error\n" +
          s"  ${s.selection.types.mkString(", ")} of ${s.subject}$filtered"
      }.mkString("\n")

  /** Cancels a subscription; `threadId` restricts it to that thread's own subscriptions. */
  def cancel(id: Int, threadId: Option[String]): Either[String, String] =
    store.get(id).filter(s => threadId.forall(_ == s.threadId)) match
      case None => Left(s"No active subscription #$id${threadId.fold("")(_ => " for this thread")}.")
      case Some(s) =>
        store.end(id)
        Right(s"Canceled subscription #$id to ${s.label}.")

/** The kinds of subject there are and their event types, in brief. Each kind comes from a source plugin; one that
  * isn't installed doesn't provide its kinds.
  */
private val SubjectKinds =
  "github.pull_request or gitlab.merge_request (its URL; ends when merged or closed): merged, closed, reopened, " +
    "pushed (its latest commit changed), ci (passed, failed, canceled; on GitHub also awaiting_approval), review " +
    "(GitHub: approved, changes_requested, commented, dismissed), comment (general, inline), reaction. " +
    "github.branch or gitlab.branch (its URL, …/tree/<branch>): pushed, with the new commits. " +
    "github.repository or gitlab.repository (its URL): tag.created. " +
    "maven_central.artifact (group:artifact): published, a new version. " +
    "maven_central.version (group:artifact:version; ends when it can be resolved): resolvable. " +
    "git.branch (a local branch, /absolute/path/to/repo#branch): moved (forward or rewritten). " +
    "bb.thread (a thread's id, thr_…; ends when it is archived or deleted): ended (archived or deleted), with its " +
    "last reply; turn.ended, with the files in its folder that changed and the moves of its branch during the turn."

private val FiltersHelp =
  "A filter is one of {\"exists\": [attribute, …]} (each attribute named has a value; an empty list has none), " +
    "{\"exact\"|\"prefix\"|\"suffix\"|\"contains\": {attribute: value, …}} (each attribute named must match, " +
    "case-sensitively; an attribute with several values matches when one does), {\"all\": [filter, …]}, " +
    "{\"any\": [filter, …]} or {\"not\": filter}."

private def textResult(text: String, isError: Boolean = false): js.Dynamic =
  js.Dynamic.literal(
    "content" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> text)),
    "isError" -> isError
  )

private def fromEither(e: Either[String, String]): js.Dynamic = e.fold(textResult(_, isError = true), textResult(_))

/** The strings of a tool argument given as an array of strings, or as one string. */
private def strings(value: js.Dynamic): List[String] =
  if js.Array.isArray(value) then value.asInstanceOf[js.Array[Any]].toList.collect { case s: String => s }
  else if js.typeOf(value) == "string" then List(value.asInstanceOf[String])
  else Nil

private def registerTools(bb: BbApi, store: Store, actions: Actions): Unit =
  bb.agents.registerTool(
    js.Dynamic.literal(
      "name" -> "subscriptions_add",
      "description" ->
        ("Subscribe this thread to events of one subject, and return at once with where it stands. Name the event " +
          "types to hear about: they are written general to specific, a type includes every type below it, and all " +
          "of them belong to one kind of subject. Write the subject as that kind is written. Filters can narrow " +
          "a type's events. bb checks every minute; if checking fails, this thread is told instead of hearing " +
          "nothing. Kinds of subject, with the types below them: " + SubjectKinds + " subscriptions_types lists " +
          "every type, with the attributes filters can test."),
      "instructions" ->
        ("To wait for a pull or merge request to merge, close, finish CI or get reviews and comments, for new " +
          "commits on a branch, for a Maven Central release, for another thread to finish, or for " +
          "a new tag, call subscriptions_add instead of polling gh or glab in a loop, a background command or a " +
          "gitlab-watch. Then end your turn: a message arrives when something happens."),
      "presentation" -> js.Dynamic.literal(
        "label" -> js.Dynamic.literal("pending" -> "Subscribing", "completed" -> "Subscribed")
      ),
      "parameters" -> js.Dynamic.literal(
        "type" -> "object",
        "properties" -> js.Dynamic.literal(
          "types" -> js.Dynamic.literal(
            "type"     -> "array",
            "items"    -> js.Dynamic.literal("type" -> "string"),
            "minItems" -> 1,
            "description" ->
              ("Event types: github.pull_request for everything about a pull request, or " +
                "github.pull_request.ci.failed and github.pull_request.merged for only those")
          ),
          "subject" -> js.Dynamic.literal(
            "type" -> "string",
            "description" ->
              "What the events happen to, as its kind is written: a URL, group:artifact[:version], /path/to/repo#branch or thr_…"
          ),
          "filters" -> js.Dynamic.literal(
            "type"                 -> "object",
            "additionalProperties" -> js.Dynamic.literal("type" -> "object"),
            "description" ->
              ("Narrows the events of a type and the types below it, keyed by that type, such as " +
                "{\"github.pull_request.comment\": {\"contains\": {\"body\": \"deploy\"}}}. " + FiltersHelp)
          ),
          "prompt" -> js.Dynamic.literal(
            "type"        -> "string",
            "description" -> "Text to get with every message about events, such as what to do about them"
          )
        ),
        "required"             -> js.Array("types", "subject"),
        "additionalProperties" -> false
      ),
      "execute" -> ((input: js.Dynamic, ctx: js.Dynamic) =>
        val prompt  = Some(Dyn.str(input.prompt)).filter(_.nonEmpty)
        val filters = if Dyn.isDefined(input.filters) then Filter.byType(ujson.read(js.JSON.stringify(input.filters))) else Right(Map.empty)
        val added = filters match
          case Left(e) => Future.successful(Left(e))
          case Right(byType) =>
            actions.add(ctx.threadId.asInstanceOf[String], Selection(strings(input.types), byType), Dyn.str(input.subject), prompt)
        added.map(fromEither).toJSPromise
      )
    )
  )
  bb.agents.registerTool(
    js.Dynamic.literal(
      "name" -> "subscriptions_types",
      "description" ->
        ("List the event types threads can subscribe to, from every installed source: what each means, which are " +
          "kinds of subject and how such a subject is written, and the attributes filters can test."),
      "presentation" -> js.Dynamic.literal(
        "label" -> js.Dynamic.literal("pending" -> "Listing event types", "completed" -> "Listed event types")
      ),
      "parameters" -> js.Dynamic.literal(
        "type" -> "object",
        "properties" -> js.Dynamic.literal(
          "type" -> js.Dynamic.literal(
            "type"        -> "string",
            "description" -> "List only this type and the types below it, such as github.pull_request"
          )
        ),
        "additionalProperties" -> false
      ),
      "execute" -> ((input: js.Dynamic, _: js.Dynamic) =>
        actions.types(Some(Dyn.str(input.`type`)).filter(_.nonEmpty)).map(fromEither).toJSPromise
      )
    )
  )
  bb.agents.registerTool(
    js.Dynamic.literal(
      "name" -> "subscriptions_who",
      "description" ->
        ("List the threads that subscribed to a subject, such as a pull or merge request, now or before, with " +
          "their titles and links. Use it to find which thread is likely working on or waiting for something. " +
          "Subscribing suggests, but doesn't prove, that a thread is working on it."),
      "presentation" -> js.Dynamic.literal(
        "label" -> js.Dynamic.literal("pending" -> "Finding subscribed threads", "completed" -> "Found subscribed threads")
      ),
      "parameters" -> js.Dynamic.literal(
        "type" -> "object",
        "properties" -> js.Dynamic.literal(
          "type" -> js.Dynamic.literal(
            "type"        -> "string",
            "description" -> "The subject's kind, such as github.pull_request, or any event type below it"
          ),
          "subject" -> js.Dynamic.literal("type" -> "string", "description" -> "The subject, as its kind is written")
        ),
        "required"             -> js.Array("type", "subject"),
        "additionalProperties" -> false
      ),
      "execute" -> ((input: js.Dynamic, _: js.Dynamic) =>
        actions.who(Dyn.str(input.`type`), Dyn.str(input.subject)).map(fromEither).toJSPromise
      )
    )
  )
  bb.agents.registerTool(
    js.Dynamic.literal(
      "name"        -> "subscriptions_list",
      "description" -> "List this thread's active subscriptions with what was last seen for each.",
      "presentation" -> js.Dynamic.literal(
        "label" -> js.Dynamic.literal("pending" -> "Listing subscriptions", "completed" -> "Listed subscriptions")
      ),
      "parameters" -> js.Dynamic.literal(
        "type"                 -> "object",
        "properties"           -> js.Dynamic.literal(),
        "additionalProperties" -> false
      ),
      "execute" -> ((_: js.Dynamic, ctx: js.Dynamic) =>
        textResult(actions.list(store.activeFor(ctx.threadId.asInstanceOf[String]), showThread = false))
      )
    )
  )
  bb.agents.registerTool(
    js.Dynamic.literal(
      "name"        -> "subscriptions_cancel",
      "description" -> "Cancel one of this thread's subscriptions by its number.",
      "presentation" -> js.Dynamic.literal(
        "label" -> js.Dynamic.literal("pending" -> "Canceling subscription", "completed" -> "Canceled subscription")
      ),
      "parameters" -> js.Dynamic.literal(
        "type" -> "object",
        "properties" -> js.Dynamic.literal(
          "id" -> js.Dynamic.literal("type" -> "integer", "description" -> "The subscription number")
        ),
        "required"             -> js.Array("id"),
        "additionalProperties" -> false
      ),
      "execute" -> ((input: js.Dynamic, ctx: js.Dynamic) =>
        fromEither(actions.cancel(input.id.asInstanceOf[Double].toInt, Some(ctx.threadId.asInstanceOf[String])))
      )
    )
  )

private val Usage =
  """Usage:
    |  bb subscriptions add <types> <subject> [--filters <json>] [--prompt <text>] [--thread <thread-id>]
    |    <types>: event types, comma-separated, general to specific: github.pull_request for everything
    |             about a pull request, github.pull_request.ci.failed,github.pull_request.merged for those
    |             alone; all of one kind of subject. `bb subscriptions types` lists them.
    |    <subject>: what they happen to, as its kind is written: a pull or merge request, branch or
    |               repository URL, group:artifact[:version], /absolute/path/to/repo#branch, or a thread id
    |    --filters: a JSON object from event type to filter, narrowing that type's events, e.g.
    |               '{"github.pull_request.comment": {"contains": {"body": "deploy"}}}'
    |    --prompt: text to get with every message about events, such as what to do about them
    |  bb subscriptions types [<type>]
    |  bb subscriptions list [--thread <thread-id> | --all]
    |  bb subscriptions who <type> <subject>
    |  bb subscriptions cancel <id>""".stripMargin

private def cliOk(stdout: String): js.Dynamic  = js.Dynamic.literal("exitCode" -> 0, "stdout" -> (stdout + "\n"))
private def cliErr(message: String): js.Dynamic = js.Dynamic.literal("exitCode" -> 1, "stderr" -> (message + "\n"))

private def runCli(store: Store, actions: Actions, argv: List[String], ctx: js.Dynamic): Future[js.Dynamic] =
  val invokingThread = Option(ctx.threadId.asInstanceOf[js.UndefOr[String]].orNull)
  def options(args: List[String], known: Set[String]): Either[String, Map[String, String]] = args match
    case Nil                                  => Right(Map.empty)
    case name :: value :: tail if known(name) => options(tail, known).map(_ + (name -> value))
    case name :: Nil if known(name)           => Left(s"$name needs a value")
    case other :: _                           => Left(s"unexpected argument: $other")
  argv match
    case "add" :: types :: subject :: rest =>
      val added = for
        opts    <- options(rest, Set("--thread", "--prompt", "--filters"))
        tid     <- opts.get("--thread").orElse(invokingThread).toRight("Run this from a bb thread, or pass --thread <thread-id>.")
        filters <- opts.get("--filters").fold(Right(Map.empty)) { json =>
                     scala.util.Try(ujson.read(json)).toEither.left.map(e => s"--filters is not JSON: ${e.getMessage}")
                       .flatMap(Filter.byType)
                   }
      yield actions.add(tid, Selection(types.split(',').map(_.trim).filter(_.nonEmpty).toList, filters), subject, opts.get("--prompt"))
      added.fold(e => Future.successful(Left(e)), identity).map(_.fold(cliErr, cliOk))
    case "types" :: Nil         => actions.types(None).map(_.fold(cliErr, cliOk))
    case "types" :: under :: Nil => actions.types(Some(under)).map(_.fold(cliErr, cliOk))
    case "list" :: "--all" :: Nil => Future.successful(cliOk(actions.list(store.active(), showThread = true)))
    case "list" :: rest =>
      Future.successful(options(rest, Set("--thread")) match
        case Left(e) => cliErr(e)
        case Right(opts) =>
          opts.get("--thread").orElse(invokingThread) match
            case None      => cliOk(actions.list(store.active(), showThread = true))
            case Some(tid) => cliOk(actions.list(store.activeFor(tid), showThread = false))
      )
    case "who" :: eventType :: subject :: Nil => actions.who(eventType, subject).map(_.fold(cliErr, cliOk))
    case "cancel" :: id :: Nil =>
      Future.successful(id.stripPrefix("#").toIntOption match
        case None    => cliErr(s"not a subscription number: $id")
        case Some(n) => actions.cancel(n, None).fold(cliErr, cliOk)
      )
    case ("--help" | "-h" | "help") :: _ => Future.successful(cliOk(Usage))
    case _                               => Future.successful(cliErr(Usage))

/** The queries other plugins use to read and change which threads wait for which. Discoverable, so a caller can
  * tell this plugin being absent from nothing waiting.
  */
private def registerRpc(bb: BbApi, store: Store, actions: Actions): Unit =
  def threadId(description: String) = js.Dynamic.literal("type" -> "string", "description" -> description)
  val edgeProperties = js.Dynamic.literal(
    "subscriberThreadId" -> threadId("The thread that will be told"),
    "targetThreadId"     -> threadId("The thread it waits on")
  )
  val edge = js.Dynamic.literal(
    "type"       -> "object",
    "required"   -> js.Array("subscriberThreadId", "targetThreadId"),
    "properties" -> edgeProperties
  )
  val message = StandardSchema.describedBy(
    js.Dynamic.literal(
      "type"       -> "object",
      "required"   -> js.Array("message"),
      "properties" -> js.Dynamic.literal("message" -> js.Dynamic.literal("type" -> "string"))
    )
  )
  def edgeOf(input: js.Dynamic): Either[String, (String, String)] =
    def str(v: js.Dynamic) = if js.typeOf(v) == "string" then Some(v.asInstanceOf[String]) else None
    for
      subscriber <- str(input.subscriberThreadId).toRight("subscriberThreadId is required")
      target     <- str(input.targetThreadId).toRight("targetThreadId is required")
    yield subscriber -> target
  def answer(result: Future[Either[String, String]]): js.Promise[js.Dynamic] =
    result
      .flatMap(_.fold(e => Future.failed(js.JavaScriptException(js.Error(e))), m => Future.successful(js.Dynamic.literal("message" -> m))))
      .toJSPromise
  bb.rpc.register(
    js.Dynamic.literal(
      "threadWaits" -> js.Dynamic.literal(
        "input"  -> StandardSchema.describedBy(js.Dynamic.literal("type" -> "null")),
        "output" -> StandardSchema.describedBy(
          js.Dynamic.literal(
            "type"       -> "object",
            "required"   -> js.Array("edges"),
            "properties" -> js.Dynamic.literal("edges" -> js.Dynamic.literal("type" -> "array", "items" -> edge))
          )
        ),
        "experimental_description" ->
          s"Every active subscription of one thread to another thread being archived or deleted (${ThreadTypes.ended})."
      ),
      "waitOnThread" -> js.Dynamic.literal(
        "input"  -> StandardSchema.describedBy(edge),
        "output" -> message,
        "experimental_description" ->
          (s"Subscribes subscriberThreadId to targetThreadId being archived or deleted (${ThreadTypes.ended}), as " +
            "`bb subscriptions add` does. Makes no subscription when the target has already finished, and none twice.")
      ),
      "stopWaitingOnThread" -> js.Dynamic.literal(
        "input"  -> StandardSchema.describedBy(edge),
        "output" -> message,
        "experimental_description" ->
          "Cancels subscriberThreadId's subscriptions that wait for targetThreadId to be archived or deleted, if it has any."
      )
    ),
    js.Dynamic.literal(
      "threadWaits" -> js.Any.fromFunction1 { (_: js.Dynamic) =>
        val edges = store.threadWaits().map { (subscriber, watched) =>
          js.Dynamic.literal("subscriberThreadId" -> subscriber, "targetThreadId" -> watched)
        }
        js.Dynamic.literal("edges" -> js.Array(edges*))
      },
      "waitOnThread" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
        answer(edgeOf(input) match
          case Left(e) => Future.successful(Left(e))
          case Right((subscriber, target)) =>
            actions.add(subscriber, Selection(List(ThreadTypes.ended)), target, prompt = None)
        )
      },
      "stopWaitingOnThread" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
        answer(Future.successful(edgeOf(input).flatMap { (subscriber, written) =>
          // Stored as waitOnThread stores it: as the thread source resolves it.
          ThreadSubject.resolve(written) match
            case Resolution.Invalid(reason) => Left(reason)
            case Resolution.Resolved(target, _) =>
              store.waitsOn(subscriber, target) match
                case Seq() => Right(s"@thread:$subscriber was not waiting on @thread:$target.")
                case waits =>
                  val (failed, canceled) = waits.toList.partitionMap(s => actions.cancel(s.id, Some(subscriber)))
                  failed.headOption.toLeft(canceled.mkString("\n"))
        }))
      }
    ),
    js.Dynamic.literal(
      "experimental_discoverable" -> true,
      "experimental_description"  ->
        "Subscriptions of threads to events; threadWaits lists which threads wait for which, waitOnThread and stopWaitingOnThread change that."
    )
  )

@JSExportTopLevel("default")
def plugin(bb: BbApi): Unit =
  val db = bb.storage.database()
  bb.storage.migrate(db, Store.migrations)
  val store   = Store(db)
  val sources = Sources(bb)
  val actions = Actions(bb, store, sources)
  val poller  = Poller(bb, store, sources)

  registerTools(bb, store, actions)

  bb.cli.register(
    js.Dynamic.literal(
      "name" -> "subscriptions",
      "summary" ->
        ("Subscribe a thread to events of a PR, MR, branch, repository, Maven Central artifact, local branch or " +
          "another thread; it is messaged when they happen"),
      "commands" -> js.Array(
        js.Dynamic.literal(
          "name"    -> "add",
          "summary" -> "Subscribe this thread (or --thread) to event types of one subject, optionally filtered",
          "usage"   -> "bb subscriptions add <types> <subject> [--filters <json>] [--prompt <text>] [--thread <thread-id>]"
        ),
        js.Dynamic.literal(
          "name"    -> "types",
          "summary" -> "List the event types threads can subscribe to, with their subjects and attributes",
          "usage"   -> "bb subscriptions types [<type>]"
        ),
        js.Dynamic.literal(
          "name"    -> "list",
          "summary" -> "List this thread's active subscriptions, another thread's, or all of them",
          "usage"   -> "bb subscriptions list [--thread <thread-id> | --all]"
        ),
        js.Dynamic.literal(
          "name"    -> "who",
          "summary" -> "List the threads that subscribed to a subject, now or before, with titles and links",
          "usage"   -> "bb subscriptions who <type> <subject>"
        ),
        js.Dynamic.literal(
          "name"    -> "cancel",
          "summary" -> "Cancel a subscription by number",
          "usage"   -> "bb subscriptions cancel <id>"
        )
      ),
      "run" -> ((argv: js.Array[String], ctx: js.Dynamic) =>
        runCli(store, actions, argv.toList, ctx).recover { case e => cliErr(e.getMessage) }.toJSPromise
      )
    )
  )

  registerRpc(bb, store, actions)

  bb.events.on("thread.deleted", (payload: js.Dynamic) => store.endAllFor(payload.thread.id.asInstanceOf[String]))
  bb.events.on("thread.archived", (payload: js.Dynamic) => store.endAllFor(payload.thread.id.asInstanceOf[String]))

  bb.background.schedule("poll", "* * * * *", () => poller.pollAll().toJSPromise)
