package threadsummaries

import activitycore.Session
import bbplugin.BbApi
import threadsummariescore.*

import scala.concurrent.{ExecutionContext, Future, Promise}
import scala.scalajs.js

/** Runs at most `limit` tasks at once; the rest wait their turn in order. */
final class Limiter(limit: Int)(using ExecutionContext):
  private var running = 0
  private val waiting = scala.collection.mutable.Queue.empty[() => Unit]

  def apply[A](task: => Future[A]): Future[A] =
    val result = Promise[A]()
    def start(): Unit =
      running += 1
      result.completeWith(Future.delegate(task))
      result.future.onComplete { _ =>
        running -= 1
        if waiting.nonEmpty then waiting.dequeue()()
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
  def write(model: Model, thread: ThreadContext, sessions: Vector[Session], to: Long): Future[WriteReport] =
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
        }.recover { case e => WriteReport(0, 0, Vector(thread.id -> Option(e.getMessage).getOrElse(e.toString))) }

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
