package billing

import bbplugin.BbApi
import bbplugin.Dyn.str
import threadsummariescore.{ThreadSummariesRpc, WorkedStretch}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** The thread-summaries plugin, reached through bb's cross-plugin RPC. Every call fails when it cannot be reached. */
final class ThreadSummaries(bb: BbApi)(using ExecutionContext):
  private def call(method: String, input: js.Any): Future[js.Dynamic] =
    bb.sdk.plugins
      .callRpc(
        js.Dynamic.literal(
          "pluginId"     -> ThreadSummariesRpc.PluginId,
          "method"       -> method,
          "input"        -> input,
          "outputSchema" -> js.Dynamic.literal("parse" -> js.Any.fromFunction1((v: js.Any) => v))
        )
      )
      .toFuture

  /** The line of each window that has one, by window key. */
  def lines(windowKeys: Vector[String]): Future[Map[String, String]] =
    call(ThreadSummariesRpc.StretchLines, js.Dynamic.literal("windowKeys" -> windowKeys.toJSArray))
      .map(_.lines.asInstanceOf[js.Array[js.Dynamic]].iterator.map(l => str(l.windowKey) -> str(l.line)).toMap)

  /** The notes of each day's time entry, by day, from the lines of that day's stretches. */
  def dayNotes(days: Vector[(String, Vector[String])]): Future[Map[String, String]] =
    val input = js.Dynamic.literal(
      "days" -> days.map((day, lines) => js.Dynamic.literal("day" -> day, "lines" -> lines.toJSArray)).toJSArray
    )
    call(ThreadSummariesRpc.DayNotes, input)
      .map(_.notes.asInstanceOf[js.Array[js.Dynamic]].iterator.map(n => str(n.day) -> str(n.notes)).toMap)

  /** Each day's stretches grouped into time entries, one per piece of work: by day, the places (from 0) of the
    * stretches each entry covers, with its notes.
    */
  def dayEntries(days: Vector[(String, Vector[WorkedStretch])]): Future[Map[String, Vector[(Vector[Int], String)]]] =
    val input = js.Dynamic.literal(
      "days" -> days.map((day, stretches) =>
        js.Dynamic.literal(
          "day"       -> day,
          "stretches" -> stretches.map(s => js.Dynamic.literal("line" -> s.line, "ms" -> s.ms.toDouble)).toJSArray
        )
      ).toJSArray
    )
    call(ThreadSummariesRpc.DayEntries, input).map(
      _.days.asInstanceOf[js.Array[js.Dynamic]].iterator.map { d =>
        str(d.day) -> d.entries.asInstanceOf[js.Array[js.Dynamic]].toVector.map(e =>
          (e.stretches.asInstanceOf[js.Array[Double]].toVector.map(_.toInt - 1), str(e.notes))
        )
      }.toMap
    )

  /** Writes the missing and stale lines of the windows, however long that takes; resolves to what went wrong, one
    * message per thread.
    */
  def write(windowKeys: Vector[String]): Future[Vector[String]] =
    def ended(runId: String): Future[Vector[String]] =
      call(ThreadSummariesRpc.AwaitRun, js.Dynamic.literal("runId" -> runId)).flatMap { r =>
        if r.done.asInstanceOf[Boolean] then
          Future.successful(
            r.failures.asInstanceOf[js.Array[js.Dynamic]].toVector.map(f => s"${str(f.threadId)}: ${str(f.error)}")
          )
        else ended(runId)
      }
    if windowKeys.isEmpty then Future.successful(Vector.empty)
    else
      call(ThreadSummariesRpc.Ensure, js.Dynamic.literal("windowKeys" -> windowKeys.toJSArray))
        .flatMap(r => ended(str(r.runId)))
