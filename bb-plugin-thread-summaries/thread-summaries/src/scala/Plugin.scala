package threadsummaries

import activitycore.Session
import bbplugin.*
import bbplugin.Dyn.str
import threadsummariescore.*

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

given ExecutionContext = ExecutionContext.parasitic

/** `bb thread-summaries` arguments. Dates are `YYYY-MM-DD` in the bb server's local time; `--to` is the last day
  * included.
  */
final case class Args(
  from: Long,
  to: Long,
  threads: Vector[String],
  projects: Vector[String],
  write: Boolean,
  json: Boolean)

object Args:
  val Usage: String =
    """bb thread-summaries sessions --from YYYY-MM-DD [--to YYYY-MM-DD] [--json]
      |bb thread-summaries threads --from YYYY-MM-DD [--to YYYY-MM-DD] [--project ID]... [--json]
      |bb thread-summaries get --from YYYY-MM-DD [--to YYYY-MM-DD] (--thread ID... | --project ID...) [--write] [--json]
      |bb thread-summaries status""".stripMargin

  private val DayPattern = """(\d{4})-(\d{2})-(\d{2})""".r

  private def day(text: String): Either[String, Long] = text match
    case DayPattern(y, m, d) =>
      val date = new js.Date(y.toInt, m.toInt - 1, d.toInt)
      if date.getFullYear() == y.toInt && date.getMonth() == m.toInt - 1 && date.getDate() == d.toInt then Right(date.getTime().toLong)
      else Left(s"not a calendar date: $text")
    case _ => Left(s"expected YYYY-MM-DD, got '$text'")

  private def nextDay(dayStart: Long): Long =
    val d = new js.Date(dayStart.toDouble)
    new js.Date(d.getFullYear().toInt, d.getMonth().toInt, d.getDate().toInt + 1).getTime().toLong

  def parse(args: List[String]): Either[String, Args] =
    def loop(rest: List[String], acc: Args, from: Option[String], to: Option[String]): Either[String, Args] = rest match
      case Nil =>
        for
          f    <- from.toRight("--from is required").flatMap(day)
          last <- to.fold[Either[String, Long]](Right(js.Date.now().toLong))(day)
          _    <- Either.cond(last >= f, (), "--to must not be before --from")
        yield acc.copy(from = f, to = if to.isDefined then nextDay(last) else last)
      case "--from" :: v :: tail    => loop(tail, acc, Some(v), to)
      case "--to" :: v :: tail      => loop(tail, acc, from, Some(v))
      case "--thread" :: v :: tail  => loop(tail, acc.copy(threads = acc.threads :+ v), from, to)
      case "--project" :: v :: tail => loop(tail, acc.copy(projects = acc.projects :+ v), from, to)
      case "--write" :: tail        => loop(tail, acc.copy(write = true), from, to)
      case "--json" :: tail         => loop(tail, acc.copy(json = true), from, to)
      case other :: _               => Left(s"unknown argument '$other'\nusage:\n$Usage")
    loop(args, Args(0, 0, Vector.empty, Vector.empty, write = false, json = false), None, None)

@JSExportTopLevel("default")
def plugin(bb: BbApi): Unit =
  val store    = Store(bb.storage)
  val reader   = Reader(bb, store)
  val recorder = Recorder(bb)
  val writer   = Writer(bb, store)

  // At low effort it answers in under 3 seconds, where Haiku deliberates for 7 or more.
  val DefaultEntriesModel = "claude-sonnet-5-5"

  val settings = bb.settings.define(
    js.Dynamic.literal(
      "model" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "Model the claude CLI runs for summaries",
        "default" -> "claude-haiku-5-5"
      ),
      "effort" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "Effort level passed to claude (low, medium, high, xhigh, max); empty for the CLI's default",
        "default" -> ""
      ),
      "entriesModel" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "Model that groups a day's stretches into time entries, at low effort: the user waits for it",
        "default" -> DefaultEntriesModel
      ),
      "claudePath" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "The claude CLI to run",
        "default" -> "claude"
      ),
      "parallelWorkers" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "Threads summarized at once",
        "default" -> "3"
      )
    )
  )

  /** The model the settings name; brings the writer's limit up to date with them too. */
  def currentModel(): Future[Model] =
    settings.get().toFuture.map { s =>
      writer.limit.limit = str(s.parallelWorkers).toIntOption.filter(_ > 0).getOrElse(3)
      Model(
        Option(str(s.claudePath).trim).filter(_.nonEmpty).getOrElse("claude"),
        Option(str(s.model).trim).filter(_.nonEmpty).getOrElse("claude-haiku-5-5"),
        Option(str(s.effort).trim).filter(_.nonEmpty),
        timeoutMs = 15 * 60_000L
      )
    }

  def projectNames(): Future[Map[String, String]] =
    bb.sdk.projects.list(js.Dynamic.literal("includePersonal" -> true)).toFuture
      .map(_.toVector.map(p => str(p.id) -> str(p.name)).toMap)
      .recover { case _ => Map.empty }

  /** The user's threads chosen by `args`, leaving out bb's own workers. */
  def candidates(args: Args): Future[Vector[ThreadInfo]] =
    reader.threads().map { all =>
      val users  = all.filter(_.isUsers)
      val chosen =
        if args.threads.nonEmpty then users.filter(t => args.threads.contains(t.id))
        else if args.projects.nonEmpty then users.filter(t => args.projects.contains(t.projectId))
        else users
      // A thread with nothing since `from` has no entries a session in the range could own.
      chosen.filter(_.updatedAt >= args.from)
    }

  def readAll(infos: Vector[ThreadInfo]): Future[Unit] =
    val limit = Limiter(4)
    Future.traverse(infos)(info => limit(reader.sync(info))).map(_ => ())

  def context(info: ThreadInfo, byId: Map[String, ThreadInfo], projects: Map[String, String]): ThreadContext =
    ThreadContext(
      info.id,
      info.title,
      projects.getOrElse(info.projectId, info.projectId),
      info.contextThreadId.map(p => ParentContext(p, byId.get(p).fold(p)(_.title), store.latestBrief(p)))
    )

  /** Runs `write` for each thread, parents first, so a subthread's run sees its parent's newest brief. */
  def parentsFirst(infos: Vector[ThreadInfo])(write: ThreadInfo => Future[WriteReport]): Future[WriteReport] =
    val (parents, children) = infos.partition(_.contextThreadId.forall(p => !infos.exists(_.id == p)))
    def all(group: Vector[ThreadInfo]) = Future.traverse(group)(write).map(_.foldLeft(WriteReport.Empty)(_ + _))
    all(parents).flatMap(a => all(children).map(a + _))

  /** The model that groups stretches into entries: a quick one, since the user waits for the answer. */
  def entriesModel(): Future[Model] =
    currentModel().zip(settings.get().toFuture).map((m, s) =>
      m.copy(
        model = Option(str(s.entriesModel).trim).filter(_.nonEmpty).getOrElse(DefaultEntriesModel),
        effort = Some("low"),
        timeoutMs = 60_000L
      )
    )

  /** Writes the missing and stale summaries of the threads' sessions starting in the range. The threads' events are
    * read already.
    */
  def writeSummaries(infos: Vector[ThreadInfo], sessions: Vector[Session], to: Long): Future[WriteReport] =
    for
      model    <- currentModel()
      projects <- projectNames()
      byId     <- reader.threads().map(_.map(t => t.id -> t).toMap)
      report   <- parentsFirst(infos)(info => writer.write(model, context(info, byId, projects), sessions, to))
    yield report

  /** Writes the missing and stale lines of the stretches, and the summaries they are written from. */
  def writeLines(stretches: Vector[StretchKey]): Future[WriteReport] =
    if stretches.isEmpty then Future.successful(WriteReport.Empty)
    else
      val byThread = stretches.groupBy(_.threadId)
      for
        model    <- currentModel()
        projects <- projectNames()
        byId     <- reader.threads().map(_.map(t => t.id -> t).toMap)
        sessions <- recorder.sessionsFromOwnerOf(stretches.map(_.start).min)
        infos     = byThread.keys.toVector.flatMap(byId.get)
        _        <- readAll(infos)
        report   <- parentsFirst(infos)(info => writer.writeLines(model, context(info, byId, projects), sessions, byThread(info.id)))
      yield report + WriteReport(0, 0, byThread.keys.toVector.filterNot(byId.contains).map(_ -> "bb no longer has this thread"))

  /** The thread's sessions starting in the range that own any of its entries. */
  def ownedSessions(info: ThreadInfo, sessions: Vector[Session], to: Long): Vector[Session] =
    sessions.filter(s => s.start < to && store.entries(info.id, s.start, ThreadSessions.ownedUntil(sessions, s)).nonEmpty)

  def ok(stdout: String): js.Dynamic   = js.Dynamic.literal("exitCode" -> 0, "stdout" -> stdout)
  def fail(stderr: String): js.Dynamic = js.Dynamic.literal("exitCode" -> 1, "stderr" -> stderr)
  def pretty(value: js.Any): String    = js.JSON.stringify(value, null: js.Array[js.Any], 2)

  def sessionsCommand(args: Args): Future[js.Dynamic] =
    recorder.sessionsFrom(args.from).map { all =>
      val inRange = all.filter(_.start < args.to)
      if args.json then
        ok(pretty(inRange.map(s => js.Dynamic.literal(
          "start" -> s.start.toDouble, "end" -> s.end.toDouble, "threadIds" -> s.threadIds.toVector.sorted.toJSArray
        )).toJSArray))
      else
        ok(inRange.map(s => s"${Times.at(s.start)} – ${Times.at(s.end)}  ${s.threadIds.size} thread(s)").mkString("\n"))
    }

  def threadsCommand(args: Args): Future[js.Dynamic] =
    for
      sessions <- recorder.sessionsFrom(args.from)
      infos    <- candidates(args)
      _        <- readAll(infos)
      projects <- projectNames()
    yield
      val inRange = sessions.filter(_.start < args.to)
      val rows = inRange.headOption.fold(Vector.empty[(ThreadInfo, Long, Long)]) { first =>
        val until = sessions.find(_.start >= args.to).fold(Long.MaxValue)(_.start)
        infos.flatMap(info => store.span(info.id, first.start, until).map((f, l) => (info, f, l)))
      }.sortBy(_._2)
      if args.json then
        ok(pretty(rows.map((t, f, l) => js.Dynamic.literal(
          "id"             -> t.id,
          "title"          -> t.title,
          "projectId"      -> t.projectId,
          "project"        -> projects.getOrElse(t.projectId, t.projectId),
          "parentThreadId" -> t.parentThreadId.orNull,
          "startedFrom"    -> t.startedFrom.orNull,
          "archived"       -> t.archivedAt.isDefined,
          "firstActivity"  -> f.toDouble,
          "lastActivity"   -> l.toDouble
        )).toJSArray))
      else
        ok(rows.map((t, f, l) =>
          s"${t.id}  ${Times.at(f)} – ${Times.at(l)}  [${projects.getOrElse(t.projectId, t.projectId)}] ${t.title}" +
            t.parentThreadId.fold("")(p => s"  (child of $p)") + t.startedFrom.fold("")(p => s"  (hidden, for $p)") + t.archivedAt.fold("")(_ => "  (archived)")
        ).mkString("\n"))

  def getCommand(args: Args): Future[js.Dynamic] =
    if args.threads.isEmpty && args.projects.isEmpty then Future.successful(fail("get needs --thread or --project"))
    else
      for
        sessions <- recorder.sessionsFrom(args.from)
        infos    <- candidates(args)
        _        <- readAll(infos)
        projects <- projectNames()
        report   <- if args.write then writeSummaries(infos, sessions, args.to) else Future.successful(WriteReport.Empty)
      yield
        val rows = infos.flatMap { info =>
          val owned = ownedSessions(info, sessions, args.to)
          Option.when(owned.nonEmpty)(info -> owned.map(o => o -> store.summary(info.id, o.start)))
        }
        val problems = report.failures.map((t, why) => s"$t: $why")
        if args.json then
          ok(pretty(js.Dynamic.literal(
            "written"  -> report.written,
            "upToDate" -> report.upToDate,
            "failures" -> problems.toJSArray,
            "threads"  -> rows.map { (info, ss) =>
              js.Dynamic.literal(
                "id"             -> info.id,
                "title"          -> info.title,
                "project"        -> projects.getOrElse(info.projectId, info.projectId),
                "parentThreadId" -> info.parentThreadId.orNull,
                "brief"          -> ss.flatMap(_._2).lastOption.map(_.brief).orNull,
                "sessions"       -> ss.map((session, summary) => js.Dynamic.literal(
                  "start"   -> session.start.toDouble,
                  "end"     -> session.end.toDouble,
                  "summary" -> summary.map(_.summary).orNull
                )).toJSArray
              )
            }.toJSArray
          )))
        else
          val body = rows.map { (info, ss) =>
            s"## ${info.title} (${info.id}, ${projects.getOrElse(info.projectId, info.projectId)})\n\n" +
              ss.map((session, summary) =>
                s"### ${writer.span(session)}\n\n${summary.fold("(not written yet; run with --write)")(_.summary)}"
              ).mkString("\n\n") +
              ss.flatMap(_._2).lastOption.fold("")(last => s"\n\n### Brief\n\n${last.brief}")
          }.mkString("\n\n")
          val head = if args.write then s"Written ${report.written}, already up to date ${report.upToDate}.\n" else ""
          ok(head + problems.map("Failed: " + _ + "\n").mkString + "\n" + body)

  def statusCommand(): Future[js.Dynamic] =
    currentModel().map { model =>
      val (entries, summaries, bootstraps, lines) = store.counts()
      val closing = store.closedSessions().fold("not started yet") { c =>
        c.writtenAtClose.fold(s"all that started by ${Times.at(c.finishedThrough)}")(at => s"through the one that started ${Times.at(at)}")
      }
      def usage(label: String, since: Long) =
        val (n, tin, tout, cost, firstWeek, lastWeek) = store.runTotals(since)
        val week = firstWeek.zip(lastWeek).fold("")((a, b) => f", 7-day utilization ${a * 100}%.0f%% → ${b * 100}%.0f%%")
        f"$label: $n calls, $tin tokens in, $tout out, list cost $$$cost%.2f$week"
      val now = js.Date.now().toLong
      ok(
        s"""Model: ${model.model} via ${model.claudePath}${model.effort.fold("")(e => s", effort $e")}
           |Threads summarized at once: ${writer.limit.limit}
           |Sessions written as they close: $closing
           |Stored: $entries entries, $summaries session summaries, $bootstraps bootstrapped briefs, $lines stretch lines
           |${usage("Last 24 hours", now - 24 * 3600_000L)}
           |${usage("All time", 0L)}""".stripMargin
      )
    }

  /** Writes the summaries of every thread of each session that has closed: the ones the user gave attention to and the
    * ones where an agent they set going worked. A thread that fails is logged and left to whoever asks for it.
    */
  def writeClosedSessions(): Future[Unit] =
    val now  = js.Date.now().toLong
    val done = store.closedSessions().getOrElse {
      val fromNowOn = ClosedSessions(now, None)
      store.putClosedSessions(fromNowOn)
      fromNowOn
    }
    recorder.sessionsFromOwnerOf(done.finishedThrough).flatMap { sessions =>
      done.next(sessions, now).fold(Future.unit) { session =>
        for
          infos  <- reader.threads().map(_.filter(t => t.isUsers && session.threadIds(t.id)))
          _      <- readAll(infos)
          report <- writeSummaries(infos, sessions.filter(_.start >= session.start), session.start + 1)
          _       = bb.log.info(s"session of ${writer.span(session)}: ${report.written} summaries written, ${report.upToDate} already there")
          _       = report.failures.foreach((t, why) => bb.log.warn(s"session of ${writer.span(session)}: thread $t was not summarized: $why"))
          _       = store.putClosedSessions(done.written(session, sessions))
          _      <- writeClosedSessions()
        yield ()
      }
    }

  // The handler answers at once: a session of many threads takes longer than a scheduled job may.
  var writingClosed = false
  bb.background.schedule(
    "closed-sessions",
    "*/10 * * * *",
    () =>
      if !writingClosed then
        writingClosed = true
        writeClosedSessions()
          .recover { case e => bb.log.warn(s"writing closed sessions failed: ${e.getMessage}") }
          .foreach(_ => writingClosed = false)
      js.Promise.resolve[Unit](())
  )

  Rpc.register(
    bb,
    store,
    days => currentModel().flatMap(writer.dayNotes(_, days)),
    days => entriesModel().flatMap(writer.dayEntries(_, days)),
    writeLines,
    (threadIds, from, to) =>
      for
        sessions <- recorder.sessionsFrom(from)
        infos    <- reader.threads().map(_.filter(t => threadIds.contains(t.id)))
        _        <- readAll(infos)
        report   <- writeSummaries(infos, sessions, to)
      yield report
  )

  bb.cli.register(
    js.Dynamic.literal(
      "name"    -> "thread-summaries",
      "summary" -> "Summaries of what happened in each thread, session by session, with each thread's brief",
      "commands" -> js.Array(
        js.Dynamic.literal("name" -> "sessions", "summary" -> "The sessions starting in a range", "usage" -> Args.Usage),
        js.Dynamic.literal("name" -> "threads", "summary" -> "Threads with activity in the sessions starting in a range", "usage" -> Args.Usage),
        js.Dynamic.literal("name" -> "get", "summary" -> "Session summaries and briefs; --write writes the missing and stale ones first", "usage" -> Args.Usage),
        js.Dynamic.literal("name" -> "status", "summary" -> "The model in use and what is stored", "usage" -> Args.Usage)
      ),
      "run" -> js.Any.fromFunction2 { (argv: js.Array[String], _: js.Dynamic) =>
        val result = argv.toList match
          case "status" :: _       => statusCommand()
          case command :: rest     =>
            Args.parse(rest) match
              case Left(message) => Future.successful(fail(message))
              case Right(args)   =>
                command match
                  case "sessions" => sessionsCommand(args)
                  case "threads"  => threadsCommand(args)
                  case "get"      => getCommand(args)
                  case other      => Future.successful(fail(s"unknown command '$other'\nusage:\n${Args.Usage}"))
          case Nil                 => Future.successful(fail(s"usage:\n${Args.Usage}"))
        result.recover { case e => fail(Option(e.getMessage).getOrElse(e.toString)) }.toJSPromise
      }
    )
  )
