package threadsummaries

import bbplugin.*
import bbplugin.Dyn.{isDefined, number, str}
import threadsummariescore.*

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*

/** Serves [[ThreadSummariesRpc]]. */
object Rpc:
  private def strings(value: js.Dynamic, name: String): Vector[String] =
    if js.Array.isArray(value) then value.asInstanceOf[js.Array[js.Dynamic]].toVector.map(str)
    else throw new RuntimeException(s"$name must be a list")

  private def time(value: js.Dynamic, name: String): Long =
    number(value).map(_.toLong).getOrElse(throw new RuntimeException(s"$name must be a time in epoch milliseconds"))

  /** @param dayNotes
    *   the notes of each day's time entry, from the lines of that day's stretches
    * @param dayEntries
    *   each day's stretches grouped into time entries with their notes
    * @param writeLines
    *   writes the missing and stale lines of the stretches
    * @param writeSummaries
    *   writes the missing and stale summaries of the threads' sessions starting in `[from, to)`
    */
  def register(
    bb: BbApi,
    store: Store,
    dayNotes: Vector[(String, Vector[String])] => Future[Map[String, String]],
    dayEntries: Vector[(String, Vector[WorkedStretch])] => Future[Map[String, Vector[(Vector[Int], String)]]],
    writeLines: Vector[StretchKey] => Future[WriteReport],
    writeSummaries: (Vector[String], Long, Long) => Future[WriteReport]
  )(using ExecutionContext): Unit =
    val runs = scala.collection.mutable.Map.empty[String, Future[WriteReport]]

    def stretchLines(input: js.Dynamic): js.Any =
      js.Dynamic.literal(
        "lines" -> strings(input.windowKeys, "windowKeys")
          .flatMap(key => StretchKey.parse(key).toOption.flatMap(store.lineToShow).map(key -> _.line))
          .map((key, line) => js.Dynamic.literal("windowKey" -> key, "line" -> line)).toJSArray
      )

    def notes(input: js.Dynamic): Future[js.Any] =
      val days = input.days.asInstanceOf[js.Array[js.Dynamic]].toVector.map(d => str(d.day) -> strings(d.lines, "lines"))
      dayNotes(days).map(written =>
        js.Dynamic.literal(
          "notes" -> written.toVector.map((day, text) => js.Dynamic.literal("day" -> day, "notes" -> text)).toJSArray
        )
      )

    def entries(input: js.Dynamic): Future[js.Any] =
      val days = input.days.asInstanceOf[js.Array[js.Dynamic]].toVector.map(d =>
        str(d.day) -> d.stretches.asInstanceOf[js.Array[js.Dynamic]].toVector.map(s =>
          WorkedStretch(str(s.line), number(s.ms).getOrElse(throw new RuntimeException("ms must be a number")).toLong)
        )
      )
      dayEntries(days).map(written =>
        js.Dynamic.literal(
          "days" -> written.toVector.map((day, es) =>
            js.Dynamic.literal(
              "day"     -> day,
              "entries" -> es.map((stretches, notes) =>
                js.Dynamic.literal("stretches" -> stretches.map(_.toDouble).toJSArray, "notes" -> notes)
              ).toJSArray
            )
          ).toJSArray
        )
      )

    def summaries(input: js.Dynamic): js.Any =
      val (from, to) = (time(input.from, "from"), time(input.to, "to"))
      js.Dynamic.literal(
        "summaries" -> strings(input.threadIds, "threadIds").flatMap(store.summaries(_, from, to)).map(s =>
          js.Dynamic.literal(
            "threadId" -> s.threadId,
            "start"    -> s.sessionStart.toDouble,
            "end"      -> s.sessionEnd.toDouble,
            "summary"  -> s.summary,
            "brief"    -> s.brief
          )
        ).toJSArray
      )

    def ensure(input: js.Dynamic): js.Any =
      val run =
        if isDefined(input.windowKeys) then
          writeLines(strings(input.windowKeys, "windowKeys").map(StretchKey.parse(_).fold(m => throw new RuntimeException(m), identity)))
        else writeSummaries(strings(input.threadIds, "threadIds"), time(input.from, "from"), time(input.to, "to"))
      val id = js.Dynamic.global.crypto.randomUUID().asInstanceOf[String]
      runs.update(id, run)
      run.failed.foreach(e => bb.log.warn(s"summary run $id failed: ${e.getMessage}"))
      js.Dynamic.literal("runId" -> id)

    def awaitRun(input: js.Dynamic): Future[js.Any] =
      runs.get(str(input.runId)) match
        case None      => Future.failed(new RuntimeException("no such summary run; the thread-summaries plugin may have restarted"))
        case Some(run) =>
          val timedOut = Promise[Option[WriteReport]]()
          val timer    = js.timers.setTimeout(ThreadSummariesRpc.AwaitMs.toDouble)(timedOut.success(None))
          Future.firstCompletedOf(Seq(run.map(Some(_)), timedOut.future)).map { ended =>
            js.timers.clearTimeout(timer)
            js.Dynamic.literal(
              "done"     -> ended.isDefined,
              "failures" -> ended.toVector.flatMap(_.failures)
                .map((threadId, error) => js.Dynamic.literal("threadId" -> threadId, "error" -> error)).toJSArray
            )
          }

    val method = js.Dynamic.literal("input" -> StandardSchema.passthrough, "output" -> StandardSchema.passthrough)
    bb.rpc.register(
      js.Dynamic.literal(
        ThreadSummariesRpc.StretchLines -> method,
        ThreadSummariesRpc.DayNotes     -> method,
        ThreadSummariesRpc.DayEntries   -> method,
        ThreadSummariesRpc.Summaries    -> method,
        ThreadSummariesRpc.Ensure       -> method,
        ThreadSummariesRpc.AwaitRun     -> method
      ),
      js.Dynamic.literal(
        ThreadSummariesRpc.StretchLines -> js.Any.fromFunction1(stretchLines),
        ThreadSummariesRpc.DayNotes     -> js.Any.fromFunction1((input: js.Dynamic) => notes(input).toJSPromise),
        ThreadSummariesRpc.DayEntries   -> js.Any.fromFunction1((input: js.Dynamic) => entries(input).toJSPromise),
        ThreadSummariesRpc.Summaries    -> js.Any.fromFunction1(summaries),
        ThreadSummariesRpc.Ensure       -> js.Any.fromFunction1(ensure),
        ThreadSummariesRpc.AwaitRun     -> js.Any.fromFunction1((input: js.Dynamic) => awaitRun(input).toJSPromise)
      )
    )
