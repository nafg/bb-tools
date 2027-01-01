package review

import bbplugin.{BbApi, Dyn}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.DynamicImplicits.truthValue
import scala.scalajs.js.JSConverters.*

/** The user's threads as work to do or done, with what is known about how far each is and what it waits for. */
final class Workload(bb: BbApi, store: Store, machines: Machines)(using ExecutionContext):
  import Workload.*

  private def rpc(plugin: String, method: String, input: js.Any): Future[js.Dynamic] =
    bb.sdk.plugins.callRpc(
      js.Dynamic.literal(
        "pluginId"     -> plugin,
        "method"       -> method,
        "input"        -> input,
        "outputSchema" -> js.Dynamic.literal("parse" -> js.Any.fromFunction1((v: js.Any) => v))
      )
    ).toFuture

  /** What another plugin says, or `otherwise` where it isn't installed or fails. */
  private def ifThere[A](otherwise: A)(ask: => Future[A]): Future[A] =
    Future.unit.flatMap(_ => ask).recover { case e =>
      bb.log.warn(s"the workload page goes without part of its data: ${e.getMessage}")
      otherwise
    }

  private def threadJson(projects: Map[String, String])(t: js.Dynamic): ujson.Obj =
    val activity = t.activity
    val inBackground = Vector(activity.activeBackgroundAgentCount, activity.activeBackgroundCommandCount, activity.activeWorkflowCount).flatMap(Dyn.number).sum
    ujson.Obj(
      "id"      -> Dyn.str(t.id),
      "title"   -> Some(Dyn.str(t.title)).filter(_.nonEmpty).getOrElse(Dyn.str(t.titleFallback)),
      "project" -> projects.getOrElse(Dyn.str(t.projectId), ""),
      "address" -> s"/projects/${Dyn.str(t.projectId)}/threads/${Dyn.str(t.id)}",
      "parent"  -> Dyn.str(t.parentThreadId),
      "running" -> (Dyn.str(t.status) == "active" || inBackground > 0),
      "failed"  -> (Dyn.str(t.status) == "error"),
      "asks"    -> truthValue(t.hasPendingInteraction),
      "unread"  -> (Dyn.number(t.latestAttentionAt).getOrElse(0d) > Dyn.number(t.lastReadAt).getOrElse(0d)),
      "last"    -> Dyn.number(t.latestAttentionAt).orElse(Dyn.number(t.updatedAt)).getOrElse(0d)
    )

  /** The open threads, the emails whose senders wait for something, and the threads that the page leaves out when the user
    * shows it to others.
    */
  def openJson(): Future[ujson.Value] =
    for
      projects <- Commits.projectNames(bb)
      threads  <- Commits.allPages(bb.sdk.threads.list(_), "archived" -> false)
      emails   <- ifThere(Vector.empty[ujson.Value])(rpc("agentmail", "inbox", js.Dynamic.literal()).map { mail =>
        for
          (list, promised) <- Vector(mail.inbox -> false, mail.snoozed -> true)
          e                <- list.asInstanceOf[js.Array[js.Dynamic]]
        yield ujson.Obj(
          "thread"   -> (if Dyn.isDefined(e.owner) then Dyn.str(e.owner.threadId) else ""),
          "sender"   -> Dyn.str(e.sender),
          "subject"  -> Dyn.str(e.subject),
          "at"       -> Dyn.number(e.receivedAt).getOrElse(0d) * 1000,
          "note"     -> Dyn.str(e.note),
          "draft"    -> truthValue(e.hasDraft),
          "promised" -> promised
        )
      })
      left     <- leftOut
    yield ujson.Obj("threads" -> threads.map(threadJson(projects)), "emails" -> emails, "leftOut" -> left.toVector)

  def closedJson(): Future[ujson.Value] =
    for
      projects <- Commits.projectNames(bb)
      threads  <- Commits.allPages(bb.sdk.threads.list(_), "archived" -> true)
    yield ujson.Obj("threads" -> threads.map(threadJson(projects)))

  /** The plans that the threads show with the Plan Progress plugin and haven't finished, by thread. */
  def stepsJson(threads: Vector[String]): Future[ujson.Value] =
    Commits.inTurn(threads)(t => ifThere(Vector.empty[ujson.Value])(unfinishedPlans(t)).map(t -> _)).map(all =>
      ujson.Obj.from(all.collect { case (t, plans) if plans.nonEmpty => t -> ujson.Arr.from(plans) })
    )

  private def unfinishedPlans(thread: String): Future[Vector[ujson.Value]] =
    rpc("plan-progress", "bars_get", js.Dynamic.literal("threadId" -> thread)).map(_.bars.asInstanceOf[js.Array[js.Dynamic]].toVector.filter(b => Dyn.str(b.state) != "done").map { bar =>
      val steps = bar.stages.asInstanceOf[js.Array[js.Dynamic]].toVector.flatMap(_.steps.asInstanceOf[js.Array[js.Dynamic]])
      ujson.Obj("title" -> Dyn.str(bar.title), "note" -> Dyn.str(bar.note), "steps" -> steps.map(s => ujson.Obj("title" -> Dyn.str(s.title), "status" -> Dyn.str(s.status))))
    })

  /** When the user gave each of the threads their attention since a time, from the Activity Recorder plugin, with the Thread Summaries plugin's line on
    * what came of it where there is one.
    */
  def workedJson(threads: Vector[String], since: Double): Future[ujson.Value] =
    ifThere(Vector.empty[ujson.Value]) {
      for
        intervals <- rpc("activity-recorder", "intervals", js.Dynamic.literal("from" -> since, "to" -> js.Date.now(), "threadIds" -> threads.toJSArray))
          .map(_.intervals.asInstanceOf[js.Array[js.Dynamic]].toVector)
        keyOf = (i: js.Dynamic) => s"${Dyn.str(i.threadId)}|${i.start}|${i.end}"
        lines <- ifThere(Map.empty[String, String])(
          rpc("thread-summaries", "stretchLines", js.Dynamic.literal("windowKeys" -> intervals.map(keyOf).toJSArray))
            .map(_.lines.asInstanceOf[js.Array[js.Dynamic]].map(l => Dyn.str(l.windowKey) -> Dyn.str(l.line)).toMap)
        )
      yield intervals.map(i => ujson.Obj("thread" -> Dyn.str(i.threadId), "at" -> Dyn.number(i.start).getOrElse(0d), "line" -> lines.getOrElse(keyOf(i), "")))
    }.map(worked => ujson.Obj("worked" -> worked))

  /** Gives the Activity Recorder plugin a stretch in which the user viewed a thread, if there is one, and says how much time it has for the thread since
    * `since`, as `today`. Nothing without that plugin.
    */
  def viewedJson(thread: String, span: Option[(String, Double, Double)], since: Double): Future[ujson.Value] =
    ifThere(ujson.Obj()) {
      for
        _ <- span.fold(Future.unit)((id, start, end) =>
          rpc("activity-recorder", "reportView", js.Dynamic.literal("id" -> id, "threadId" -> thread, "start" -> start, "end" -> end)).map(_ => ())
        )
        // This thread's time is picked out here: asked for it alone, the plugin would also count what the user spent speaking to others.
        all <- rpc("activity-recorder", "intervals", js.Dynamic.literal("from" -> since, "to" -> js.Date.now()))
      yield ujson.Obj("today" -> all.intervals.asInstanceOf[js.Array[js.Dynamic]].toVector.filter(i => Dyn.str(i.threadId) == thread).map(i => Dyn.number(i.end).getOrElse(0d) - Dyn.number(i.start).getOrElse(0d)).sum)
    }

  /** A thread as the lists have it, for what it is doing: `running`, `asks` or `failed`. Empty if it isn't open. */
  def statusJson(thread: String): Future[ujson.Value] =
    // From a list, because a thread fetched alone doesn't say what runs in its background.
    Commits.allPages(bb.sdk.threads.list(_), "archived" -> false).map(_.find(t => Dyn.str(t.id) == thread).fold(ujson.Obj())(threadJson(Map.empty)))

  /** The latest brief of a thread from the Thread Summaries plugin. Empty if there is none or it can't be read. */
  def briefJson(thread: String): Future[ujson.Value] =
    ifThere("")(
      rpc("thread-summaries", "summaries", js.Dynamic.literal("threadIds" -> js.Array(thread), "from" -> 0, "to" -> js.Date.now()))
        .map(_.summaries.asInstanceOf[js.Array[js.Dynamic]].toVector.maxByOption(s => Dyn.number(s.start)).fold("")(s => Dyn.str(s.brief)))
    ).map(brief => ujson.Obj("brief" -> brief))

  /** What there is about the past year in the repositories under a folder with the name `group`: the release notes in the commits, newest first, and
    * when each commit on the main branch was written, other than merges. Also the themes saved for the group.
    */
  def pastYearJson(group: String): Future[ujson.Value] =
    val repos = store.allPlaces.map(_.repo).distinct.filter(r => r.machine.isEmpty && r.folder.contains(s"/$group/"))
    Commits.inTurn(repos)(repo =>
      ifThere(Vector.empty[ujson.Value])(
        machines.git(repo)("log", "--tags", "--since=1 year ago", "--format=%x1e%cI%x1f%(trailers:key=Changelog-Type,valueonly,separator=%x1d)%x1f%(trailers:key=Changelog,valueonly,separator=%x1d)")
          .map(_.split('\u001e').toVector.map(_.split('\u001f').toVector).collect {
            case Vector(at, kind, notes) if notes.trim.nonEmpty =>
              val lines = notes.split('\u001d').toVector.map(_.trim.replaceAll("\\s+", " "))
              ujson.Obj("at" -> at.trim, "kind" -> kind.trim, "title" -> lines.head, "more" -> lines.tail.mkString(" "))
          })
      )
    ).zip(Commits.inTurn(repos)(repo =>
      ifThere(Vector.empty[String])(machines.git(repo)("log", "origin/HEAD", "--no-merges", "--since=1 year ago", "--format=%aI").map(_.linesIterator.filter(_.nonEmpty).toVector))
    )).zip(bb.storage.kv.get(s"$ThemesKey$group").toFuture).map { case ((all, landed), themes) =>
      ujson.Obj("released" -> all.flatten.sortBy(_("at").str).reverse, "landed" -> landed.flatten, "themes" -> (if Dyn.isDefined(themes) then ujson.read(themes.asInstanceOf[String]) else ujson.Arr()))
    }

  def saveThemes(group: String, themes: ujson.Value): Future[Unit] =
    bb.storage.kv.set(s"$ThemesKey$group", ujson.write(themes)).toFuture.map(_ => ())

  private def leftOut: Future[Set[String]] =
    bb.storage.kv.get(LeftOutKey).toFuture.map(stored => if Dyn.isDefined(stored) then stored.asInstanceOf[js.Array[String]].toSet else Set.empty)

  /** Remembers whether the page leaves a thread out when the user shows it to others. */
  def leaveOut(thread: String, on: Boolean): Future[Unit] =
    leftOut.flatMap(now => bb.storage.kv.set(LeftOutKey, js.Array((if on then now + thread else now - thread).toSeq*)).toFuture).map(_ => ())

object Workload:
  private val LeftOutKey = "workload:left-out"
  private val ThemesKey  = "workload:themes:"
