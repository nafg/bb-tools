package review

import bbplugin.{BbApi, Dyn}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.DynamicImplicits.truthValue

/** The user's threads as work to do or done, with what is known about how far each is and what it waits for. */
final class Workload(bb: BbApi)(using ExecutionContext):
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

  /** The latest brief of a thread from the Thread Summaries plugin. Empty if there is none or it can't be read. */
  def briefJson(thread: String): Future[ujson.Value] =
    ifThere("")(
      rpc("thread-summaries", "summaries", js.Dynamic.literal("threadIds" -> js.Array(thread), "from" -> 0, "to" -> js.Date.now()))
        .map(_.summaries.asInstanceOf[js.Array[js.Dynamic]].toVector.maxByOption(s => Dyn.number(s.start)).fold("")(s => Dyn.str(s.brief)))
    ).map(brief => ujson.Obj("brief" -> brief))

  private def leftOut: Future[Set[String]] =
    bb.storage.kv.get(LeftOutKey).toFuture.map(stored => if Dyn.isDefined(stored) then stored.asInstanceOf[js.Array[String]].toSet else Set.empty)

  /** Remembers whether the page leaves a thread out when the user shows it to others. */
  def leaveOut(thread: String, on: Boolean): Future[Unit] =
    leftOut.flatMap(now => bb.storage.kv.set(LeftOutKey, js.Array((if on then now + thread else now - thread).toSeq*)).toFuture).map(_ => ())

object Workload:
  private val LeftOutKey = "workload:left-out"
