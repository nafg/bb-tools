package threadsummaries

import activitycore.{ActivityJson, AgentSpan, Interval, Session, Sessions, Window}
import bbplugin.BbApi

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** The activity recorder, for the sessions: its attention intervals and the agent spans that keep sessions open. */
final class Recorder(bb: BbApi)(using ExecutionContext):
  /** How far before a range sessions are worked out from, so a session starting in the range starts where it would
    * over the whole recording, not where the range cuts it.
    */
  val LookbackMs: Long = 7L * 24 * 3600_000

  private def call(method: String, from: Long, to: Long): Future[js.Dynamic] =
    bb.sdk.plugins
      .callRpc(
        js.Dynamic.literal(
          "pluginId"     -> "activity-recorder",
          "method"       -> method,
          "input"        -> js.Dynamic.literal("from" -> from.toDouble, "to" -> to.toDouble),
          "outputSchema" -> js.Dynamic.literal("parse" -> js.Any.fromFunction1((v: js.Any) => v))
        )
      )
      .toFuture

  private def orFail[A](what: String)(result: Either[String, A]): A =
    result.fold(problem => throw new RuntimeException(s"the activity recorder's $what output could not be read: $problem"), identity)

  /** The attention intervals reaching into `[from, to)`, with time in them. */
  def intervals(from: Long, to: Long): Future[Vector[Interval]] =
    call("intervals", from, to).map(r => orFail("intervals")(ActivityJson.intervals(r)).filter(i => i.end > i.start))

  /** The sessions starting in `[from, to)`, oldest first, with every later session up to now after them, since a
    * session's entries run to the next one's start.
    */
  def sessions(from: Long, to: Long): Future[Vector[Session]] =
    val now   = js.Date.now().toLong
    val start = from - LookbackMs
    intervals(start, now).zip(call("agentSpans", start, now).map(r => orFail("agentSpans")(ActivityJson.agentSpans(r)))).map {
      (intervals, spans) =>
        Sessions.of(intervals.map(i => Window(i.threadId, "", i.start, i.end)), spans).filter(_.start >= from)
    }
