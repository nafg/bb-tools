package threadsummaries

import activitycore.Session
import bbplugin.BbApi
import threadsummariescore.*

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js

/** Runs at most `limit` tasks at once; the rest wait their turn in order. A changed limit applies from the next task
  * on.
  */
final class Limiter(var limit: Int)(using ExecutionContext):
  private var running = 0
  private val waiting = scala.collection.mutable.Queue.empty[() => Unit]

  def apply[A](task: => Future[A]): Future[A] =
    val result = Promise[A]()
    def start(): Unit =
      running += 1
      result.completeWith(Future.delegate(task))
      result.future.onComplete { _ =>
        running -= 1
        while running < limit && waiting.nonEmpty do waiting.dequeue()()
      }
    if running < limit then start() else waiting.enqueue(() => start())
    result.future

/** What a write did: sessions written, sessions already up to date, and failures by thread. */
final case class WriteReport(written: Int, upToDate: Int, failures: Vector[(String, String)]):
  def +(other: WriteReport): WriteReport =
    WriteReport(written + other.written, upToDate + other.upToDate, failures ++ other.failures)

object WriteReport:
  val Empty: WriteReport = WriteReport(0, 0, Vector.empty)

/** Writes each thread's session summaries in order, each from the brief the one before it left. A closed session's
  * summary is final; the latest session's is written again when the thread has entries newer than the ones it read.
  */
final class Writer(bb: BbApi, store: Store)(using ExecutionContext):
  def span(session: Session): String = s"${Times.at(session.start)} to ${Times.at(session.end)}"

  /** Threads written at once, across every run. */
  val limit = Limiter(1)

  /** Each thread's latest work; new work on it starts after that ends, so two runs never write one thread at once. */
  private val latest = scala.collection.mutable.Map.empty[String, Future[Unit]]

  private def inTurn[A](threadId: String)(work: => Future[A]): Future[A] =
    val result = latest.getOrElse(threadId, Future.unit).flatMap(_ => limit(work))
    latest.update(threadId, result.map(_ => ()).recover { case _ => () })
    result

  private def reportingFailure(threadId: String)(work: Future[WriteReport]): Future[WriteReport] =
    work.recover { case e => WriteReport(0, 0, Vector(threadId -> Option(e.getMessage).getOrElse(e.toString))) }

  /** The parsed answer, or a failure that quotes the answer's start, so a bad answer can be seen in the report. */
  private def orFail[A](answer: String, parsed: Either[String, A]): A =
    parsed.fold(problem => throw new RuntimeException(s"$problem; it began: ${answer.take(300)}"), identity)

  /** Each entry's seq with its rendered text. */
  private def transcript(entries: Seq[StoredEntry]): Vector[(Long, String)] =
    entries.toVector.map(e => e.seq -> s"[${Times.at(e.at)}] ${e.text}")

  /** The thread's brief as of `before`: its latest summary or bootstrap before then, brought up to date with any
    * entries since that are not in it, in chunks. Each chunk's brief is stored, so a failed chunk is retried from
    * the one before it.
    */
  def briefBefore(model: Model, thread: ThreadContext, before: Long): Future[Option[String]] =
    val fromSummary   = store.latestSummaryBefore(thread.id, before).map(s => (s.throughSeq, s.brief))
    val fromBootstrap = store.bootstrap(thread.id, before).map(b => (b.throughSeq, b.brief))
    val base          = (fromSummary.toSeq ++ fromBootstrap).maxByOption(_._1)
    val rest          = store.entriesBefore(thread.id, base.fold(-1L)(_._1), before)
    Prompts.parts(transcript(rest)).foldLeft(Future.successful(base.map(_._2))) { case (prior, (throughSeq, chunk)) =>
      prior.flatMap { brief =>
        model.ask(Prompts.System, Prompts.bootstrap(thread, brief, chunk)).map { answer =>
          store.recordRun(thread.id, "bootstrap", model.model, answer.usage)
          val next = orFail(answer.text, Prompts.parseBrief(answer.text))
          store.putBootstrap(StoredBootstrap(thread.id, before, throughSeq, next))
          Some(next)
        }
      }
    }

  /** Writes the missing and stale summaries of the thread's sessions among `sessions` starting before `to`. `sessions`
    * are every session from the range's start on, oldest first.
    */
  def write(model: Model, thread: => ThreadContext, sessions: Vector[Session], to: Long): Future[WriteReport] =
    reportingFailure(thread.id)(inTurn(thread.id)(writeSummaries(model, thread, sessions, to)))

  /** Writes the missing and stale lines of the thread's `stretches`, after the summaries of the sessions from the first
    * of them to the last, which the lines are written from. A line is stale once its session's summary has read more
    * than it had then. `sessions` are every session from the first stretch's on, oldest first.
    */
  def writeLines(model: Model, thread: => ThreadContext, sessions: Vector[Session], stretches: Vector[StretchKey]): Future[WriteReport] =
    val bySession = stretches.groupBy(s => ThreadSessions.owner(sessions, s.start)).toVector
      .collect { case (Some(session), own) => session -> own.sortBy(_.start) }.sortBy(_._1.start)
    val outside   = stretches.filter(s => ThreadSessions.owner(sessions, s.start).isEmpty)
    reportingFailure(thread.id)(inTurn(thread.id) {
      if outside.nonEmpty then
        Future.failed(new RuntimeException(s"no recorded session holds ${outside.map(_.text).mkString(", ")}"))
      else
        val context = thread
        writeSummaries(model, context, sessions.filter(_.start >= bySession.head._1.start), bySession.last._1.start + 1).flatMap { report =>
          bySession.foldLeft(Future.successful(report)) { case (prior, (session, own)) =>
            prior.flatMap(r => writeSessionLines(model, context, session, own).map(_ => r))
          }
        }
    })

  private def writeSessionLines(model: Model, thread: ThreadContext, session: Session, stretches: Vector[StretchKey]): Future[Unit] =
    val summary    = store.summary(thread.id, session.start)
    val throughSeq = summary.fold(-1L)(_.throughSeq)
    val pending    = stretches.filterNot(s => store.line(s.text).exists(_.throughSeq >= throughSeq))
    if pending.isEmpty then Future.unit
    else
      val described = pending.map(s =>
        StretchToDescribe(
          s"${Times.at(s.start)} to ${Times.at(s.end)}",
          store.entries(thread.id, s.start, Some(s.end)).flatMap(e => Activity.userText(e.text))
        )
      )
      for
        brief  <- summary.fold(briefBefore(model, thread, session.start))(s => Future.successful(Some(s.brief)))
        answer <- model.ask(Prompts.System, Prompts.stretchLines(thread, brief, summary.map(_.summary), described))
      yield
        store.recordRun(thread.id, "lines", model.model, answer.usage)
        orFail(answer.text, Prompts.parseStretchLines(answer.text, pending.size)).zip(pending)
          .foreach((line, s) => store.putLine(StoredLine(s.text, throughSeq, line), model.model))

  /** The notes of each day's time entry, from the lines of that day's stretches. */
  def dayNotes(model: Model, days: Vector[(String, Vector[String])]): Future[Map[String, String]] =
    model.ask(Prompts.System, Prompts.dayNotes(days)).map { answer =>
      store.recordRun("", "notes", model.model, answer.usage)
      orFail(answer.text, Prompts.parseDayNotes(answer.text, days.map(_._1))).view.mapValues(_.take(500)).toMap
    }

  /** Each day's stretches grouped into time entries, one per piece of work: the numbers (from 1) of the stretches
    * each entry covers, and its notes. Notes longer than [[Prompts.EntryNotesMax]] are written again shorter; any that
    * still are too long come as they are.
    */
  def dayEntries(model: Model, days: Vector[(String, Vector[WorkedStretch])]): Future[Map[String, Vector[(Vector[Int], String)]]] =
    def ask(prompt: String): Future[String] =
      model.ask(Prompts.EntriesSystem, prompt).map { answer =>
        store.recordRun("", "entries", model.model, answer.usage)
        answer.text
      }
    ask(Prompts.dayEntries(days)).flatMap { answer =>
      val byDay = orFail(answer, Prompts.parseDayEntries(answer, days.map((day, stretches) => day -> stretches.map(_.line))))
      byDay.values.flatten.map(_._2).filter(_.length > Prompts.EntryNotesMax).toVector.distinct match
        case Vector() => Future.successful(byDay)
        case long     =>
          ask(Prompts.shorterNotes(long)).map { again =>
            val shorter = Prompts.parseStretchLines(again, long.length).fold(_ => Map.empty, long.zip(_).toMap)
            byDay.view.mapValues(_.map((stretches, notes) => stretches -> shorter.getOrElse(notes, notes))).toMap
          }.recover { case _ => byDay }
    }

  private def writeSummaries(model: Model, thread: ThreadContext, sessions: Vector[Session], to: Long): Future[WriteReport] =
    val owned = sessions.filter(_.start < to).flatMap { s =>
      val entries = store.entries(thread.id, s.start, ThreadSessions.ownedUntil(sessions, s))
      Option.when(entries.nonEmpty)(s -> entries)
    }
    owned.headOption match
      case None             => Future.successful(WriteReport.Empty)
      case Some((first, _)) =>
        briefBefore(model, thread, first.start).flatMap { briefIn =>
          owned.foldLeft(Future.successful((briefIn, WriteReport.Empty))) { case (prior, (session, entries)) =>
            prior.flatMap { (brief, report) =>
              store.summary(thread.id, session.start).filter(_.throughSeq >= entries.last.seq) match
                case Some(done) => Future.successful((Some(done.brief), report + WriteReport(0, 1, Vector.empty)))
                case None       =>
                  writeSession(model, thread, session, entries, brief).map(s => (Some(s.brief), report + WriteReport(1, 0, Vector.empty)))
            }
          }.map(_._2)
        }

  /** One session, read in parts when it is too long for one prompt: each part's brief goes into the next, and the
    * parts' notes are joined.
    */
  private def writeSession(model: Model, thread: ThreadContext, session: Session, entries: Vector[StoredEntry], briefIn: Option[String]): Future[StoredSummary] =
    val parts = Prompts.parts(transcript(entries)).map(_._2)
    parts.zipWithIndex.foldLeft(Future.successful((briefIn, Vector.empty[String]))) { case (prior, (part, i)) =>
      prior.flatMap { (brief, notes) =>
        model.ask(Prompts.System, Prompts.session(thread, brief, span(session), part, i + 1, parts.size)).map { answer =>
          store.recordRun(thread.id, "session", model.model, answer.usage)
          val out = orFail(answer.text, Prompts.parseSession(answer.text))
          (Some(out.brief), notes :+ out.summary)
        }
      }
    }.map { (brief, notes) =>
      val summary = StoredSummary(
        thread.id,
        session.start,
        session.end,
        entries.last.seq,
        notes.mkString("\n\n"),
        brief.getOrElse(""),
        model.model,
        js.Date.now().toLong
      )
      store.putSummary(summary)
      summary
    }

/** Times as the transcripts and listings show them, in the bb server's local time. */
object Times:
  private val Days   = Vector("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")
  private val Months = Vector("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  /** `Mon Oct 21 14:05`. */
  def at(ms: Long): String =
    val d = new js.Date(ms.toDouble)
    f"${Days(d.getDay().toInt)} ${Months(d.getMonth().toInt)} ${d.getDate().toInt}%02d ${d.getHours().toInt}%02d:${d.getMinutes().toInt}%02d"
