package threadsummaries

import activitycore.{ActivityJson, AgentSpan, Interval, Session, Sessions, Window}
import bbplugin.BbApi
import threadsummariescore.ThreadSessions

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

  /** Every session starting at or after `from`, up to now, oldest first. */
  def sessionsFrom(from: Long): Future[Vector[Session]] = sessionsAround(from).map(_.filter(_.start >= from))

  /** The session that owns `at` and every later one, oldest first. */
  def sessionsFromOwnerOf(at: Long): Future[Vector[Session]] =
    sessionsAround(at).map(all => ThreadSessions.owner(all, at).fold(all)(first => all.filter(_.start >= first.start)))

  private def sessionsAround(from: Long): Future[Vector[Session]] =
    val now   = js.Date.now().toLong
    val start = from - LookbackMs
    intervals(start, now).zip(call("agentSpans", start, now).map(r => orFail("agentSpans")(ActivityJson.agentSpans(r)))).map {
      (intervals, spans) =>
        Sessions.of(intervals.map(i => Window(i.threadId, "", i.start, i.end)), spans)
    }
