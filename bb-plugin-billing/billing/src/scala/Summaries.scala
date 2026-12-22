package billing

import activitycore.Window

import bbplugin.BbApi
import bbplugin.Dyn.{isDefined, number, str}
import billingcore.ToolCall
import threadsummariescore.WorkedStretch

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** Who said or did a thing in a thread. */
enum Speaker:
  case User, Agent, Work

/** One turn of a thread's conversation: what the user wrote, what the agent answered, or a command or tool the agent
  * ran, with when and its position in the thread.
  */
final case class Message(at: Long, seq: String, speaker: Speaker, text: String, call: Option[ToolCall] = None)

/** Reads a thread's whole conversation from bb's timeline, both sides and the agent's work, oldest first, the way the
  * recap plugin does.
  */
final class Conversation(bb: BbApi, store: Store)(using ExecutionContext):
  /** Pages of the timeline read at most. The timeline is read from the newest page back, so a thread longer than this
    * loses its oldest part: a stretch from before that has no messages to count or to summarize. The limit only guards
    * against a runaway; a thread of a few thousand rows is read whole.
    */
  private val MaxPages = 600

  /** A timeline row as it is kept between reads: its id, and the messages it and its nested rows hold. The rows
    * themselves are not kept: they carry far more than the messages (tool arguments and output), for every thread read.
    */

  /** Each thread's timeline rows from its last read, oldest first, back to the thread's start. They are kept in the
    * store too, so a read after the plugin starts again meets them on the newest page instead of reading the whole
    * timeline.
    */
  private val known = scala.collection.mutable.Map.empty[String, Vector[Row]]

  private def knownRows(threadId: String): Vector[Row] =
    known.getOrElseUpdate(threadId, store.conversationRows(threadId).flatMap(Conversation.decodeRows).getOrElse(Vector.empty))

  /** The thread's conversation. A thread read before is read again only from its newest page back to the first page
    * that meets the rows kept from then: the rows of the pages read come fresh (a turn that was running has changed),
    * older rows are taken from then.
    */
  def of(threadId: String): Future[Vector[Message]] =
    val before   = knownRows(threadId)
    val beforeAt = before.zipWithIndex.map((r, i) => r.id -> i).toMap
    def page(cursor: Option[(String, Double)], acc: Vector[js.Dynamic], n: Int): Future[(Vector[js.Dynamic], Boolean)] =
      val request = js.Dynamic.literal("threadId" -> threadId, "includeNestedRows" -> "true")
      cursor.foreach { (id, seq) =>
        request.updateDynamic("beforeAnchorId")(id)
        request.updateDynamic("beforeAnchorSeq")(seq.toLong.toString)
      }
      bb.sdk.threads.timeline(request).toFuture.flatMap { response =>
        val rows  = response.rows.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].fold(Vector.empty)(_.toVector)
        // A null `olderCursor` means the page reached the thread's start.
        val older = Option(response.timelinePage).filter(isDefined).map(_.olderCursor).filter(isDefined)
        val meets = rows.exists(r => beforeAt.contains(str(r.id)))
        older match
          case Some(c) if n + 1 < MaxPages && rows.nonEmpty && !meets =>
            page(Some((str(c.anchorId), number(c.anchorSeq).getOrElse(0.0))), rows ++ acc, n + 1)
          case _                                                          =>
            Future.successful((rows ++ acc, older.isEmpty || rows.isEmpty))
      }
    page(None, Vector.empty, 0).map { (freshRows, reachedStart) =>
      val fresh     = freshRows.map(r => Row(str(r.id), flatten(Vector(r)).flatMap(message)))
      val freshIds  = fresh.map(_.id).toSet
      val oldestMet = fresh.flatMap(r => beforeAt.get(r.id)).minOption
      val rows      = oldestMet match
        case Some(i) if !reachedStart => before.take(i).filterNot(r => freshIds(r.id)) ++ fresh
        case _                        => fresh
      known.update(threadId, rows)
      if rows != before then store.saveConversationRows(threadId, Conversation.encodeRows(rows))
      rows.flatMap(_.messages).sortBy(_.at)
    }.recover {
      // A deleted thread (bb answers `thread_not_found`) has no conversation left; its recorded time remains.
      case e if isThreadNotFound(e) => Vector.empty
    }

  /** Rows with their nested rows, in order. */
  private def flatten(rows: Vector[js.Dynamic]): Vector[js.Dynamic] =
    rows.flatMap { row =>
      val nested = Vector("children", "childRows").flatMap(k =>
        row.selectDynamic(k).asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].toOption.map(_.toVector).getOrElse(
          Vector.empty
        )
      )
      row +: flatten(nested)
    }

  private def message(row: js.Dynamic): Option[Message] =
    val at  = number(row.createdAt).map(_.toLong)
    val seq =
      Option(str(row.messageSeq)).filter(_.nonEmpty).orElse(Option(str(row.id)).filter(_.nonEmpty)).getOrElse("")
    str(row.kind) match
      case "conversation" =>
        val text = str(row.text).trim
        str(row.role) match
          // The user's own words, as the recorder tells them: not another thread's message, not a bb notice.
          case "user" if str(row.initiator) == "user" && str(row.senderThreadId).isEmpty && !text.startsWith("[bb ") =>
            at.filter(_ => text.nonEmpty).map(Message(_, seq, Speaker.User, text))
          case "assistant" => at.filter(_ => text.nonEmpty).map(Message(_, seq, Speaker.Agent, text))
          case _           => None
      case "work"         =>
        val text = str(row.workKind) match
          case "command" => Option(str(row.command)).filter(_.nonEmpty).map(c => s"ran: $c")
          // Converse's wait for more speech is listening, not work.
          case "tool"    =>
            Option(str(row.toolName)).filter(t => t.nonEmpty && !t.endsWith("converse_wait_for_more_speech")).map(t =>
              s"used $t" + Option(str(row.description)).filter(_.nonEmpty).fold("")(d => s": $d")
            )
          case _         => Option(str(row.description)).filter(_.nonEmpty)
        val call = Option(str(row.toolName)).filter(_.nonEmpty).map { name =>
          val args = Option(row.toolArgs).filter(isDefined).map(a => js.JSON.stringify(a)).getOrElse("")
          ToolCall(at.getOrElse(0L), name, args.take(300))
        }
        at.zip(text).map((a, t) => Message(a, seq, Speaker.Work, t, call))
      case _              => None

/** A timeline row as it is kept between reads: its id, and the messages it and its nested rows hold. The rows
  * themselves are not kept: they carry far more than the messages (tool arguments and output), for every thread read.
  */
private final case class Row(id: String, messages: Vector[Message])

object Conversation:
  private def encodeMessage(m: Message): js.Dynamic =
    val o = js.Dynamic.literal("at" -> m.at.toDouble, "seq" -> m.seq, "speaker" -> m.speaker.toString, "text" -> m.text)
    m.call.foreach(c => o.updateDynamic("call")(js.Dynamic.literal("at" -> c.at.toDouble, "name" -> c.name, "args" -> c.args)))
    o

  private def decodeMessage(o: js.Dynamic): Option[Message] =
    for
      at      <- number(o.at).map(_.toLong)
      speaker <- Speaker.values.find(_.toString == str(o.speaker))
    yield Message(
      at,
      str(o.seq),
      speaker,
      str(o.text),
      Option(o.call).filter(isDefined).flatMap(c => number(c.at).map(a => ToolCall(a.toLong, str(c.name), str(c.args))))
    )

  private[billing] def encodeRows(rows: Vector[Row]): String =
    js.JSON.stringify(js.Array(rows.map(r =>
      js.Dynamic.literal("id" -> r.id, "messages" -> js.Array(r.messages.map(encodeMessage)*))
    )*))

  /** The rows, or None when the text is not rows as [[encodeRows]] writes them (they are then read again whole). */
  private[billing] def decodeRows(text: String): Option[Vector[Row]] =
    scala.util.Try(js.JSON.parse(text).asInstanceOf[js.Array[js.Dynamic]].toVector.map { r =>
      Row(str(r.id), r.messages.asInstanceOf[js.Array[js.Dynamic]].toVector.flatMap(decodeMessage))
    }).toOption.filter(_.forall(_.id.nonEmpty))

/** One-line descriptions of windows, and the notes of each day's entry.
  *
  * The lines come from the thread-summaries plugin, which reads each thread once and keeps its context; see
  * [[ThreadSummaries]]. A stretch it has not described keeps the line billing wrote itself, when it did that. A window
  * with no line shows the user's first message in it.
  *
  * The notes are written by that plugin too, from the day's lines, and kept here.
  */
final class Summaries(bb: BbApi, store: Store, threadSummaries: ThreadSummaries)(using ExecutionContext):
  /** Whether lines and notes can be written now. */
  def available(): Future[Boolean] = threadSummaries.lines(Vector.empty).map(_ => true).recover { case _ => false }

  /** What a window says when no model has described it yet: the user's first message in it, else the agent's first
    * reply, else the thread title. A long message is cut after a whole word and ends with "…".
    */
  def fallbackWindow(threadTitle: String, messages: Vector[Message]): String =
    messages.find(_.speaker == Speaker.User).orElse(messages.find(_.speaker == Speaker.Agent))
      .map(m => plain(m.text)).filter(_.nonEmpty)
      .map(text =>
        if text.length <= 100 then text
        else
          val upTo = text.take(99)
          upTo.take(Some(upTo.lastIndexOf(' ')).filter(_ > 0).getOrElse(99)) + "…"
      )
      .getOrElse(threadTitle)

  /** A message without the tags bb and converse put in front of it, on one line. */
  private def plain(text: String): String =
    text
      .replaceAll("\\[/?heard\\]", " ")
      // Leading tags bb and converse add: "[bb message …]", "(Spoken before …)", "(The user interrupted …)".
      .replaceAll("^\\s*(\\[[^\\]]*\\]|\\([^)]*\\))\\s*", "")
      .replaceAll("\\s+", " ")
      .trim

  /** The line of each window that has one, by window key. Without the thread-summaries plugin, only the lines billing
    * wrote itself.
    */
  def lines(windows: Seq[Window]): Future[Map[String, String]] =
    val keys = windows.map(_.key).distinct.toVector
    val own  = store.windowSummaries(keys)
    if keys.isEmpty then Future.successful(Map.empty)
    else
      threadSummaries.lines(keys).map(own ++ _).recover { case e =>
        bb.log.warn(s"the lines of stretches could not be read from the thread-summaries plugin: ${errorMessage(e)}")
        own
      }

  /** A day whose entry notes are wanted: its stretches in the order they happened. */
  final case class DayToNote(day: String, stretches: Vector[Window])

  /** The cache key of a day's notes: the day and the stretch lines it is made of, so new or struck stretches ask for
    * new notes while an unchanged day keeps its own. A stretch goes in by its start, since the one the user is in
    * moves its end.
    */
  private def dayKey(day: String, lines: Seq[(Window, String)]): String =
    s"$day|" + lines.map((w, line) => s"${w.threadId}|${w.start}=${line.hashCode}").mkString("|")

  /** The key notes were kept under before, with each stretch's end in it. */
  private def oldDayKey(day: String, lines: Seq[(Window, String)]): String =
    s"$day|" + lines.map((w, line) => s"${w.key}=${line.hashCode}").mkString("|")

  /** The kept notes of a day made of these stretches with these lines. */
  def notes(day: String, lines: Seq[(Window, String)]): Option[String] =
    store.dayNotes(dayKey(day, lines)).orElse(store.dayNotes(oldDayKey(day, lines)))

  /** Writes the line of each of these stretches that has none; resolves to what went wrong, one message per thread. */
  def writeLines(stretches: Vector[Window]): Future[Vector[String]] =
    val own = store.windowSummaries(stretches.map(_.key))
    threadSummaries.write(stretches.map(_.key).filterNot(own.contains))

  /** Writes the line of every stretch that has none, then the notes of every day that has none for its current lines:
    * one paragraph per day, for the client, within Zoho's 500 characters. A day with a stretch that got no line is
    * left without notes. Fails, after writing what it can, when anything could not be written; then stretches keep
    * their fallback lines and days keep their joined lines.
    */
  def describe(stretches: Vector[Window], days: Vector[DayToNote]): Future[Unit] =
    for
      failures <- writeLines(stretches)
      known    <- lines(stretches)
      pending   = days.filter(_.stretches.forall(w => known.contains(w.key)))
                    .map(d => d.day -> d.stretches.map(w => w -> known(w.key)))
                    .filter((day, own) => notes(day, own).isEmpty)
      _        <- pending.grouped(DaysPerCall).foldLeft(Future.unit)((prior, some) => prior.flatMap(_ => writeNotes(some)))
      _        <- if failures.isEmpty then Future.unit else Future.failed(new RuntimeException(failures.mkString("; ")))
    yield ()

  /** The stretches of each day, with their lines and billable time, grouped into time entries: one per piece of work, with its notes. A
    * day of one stretch is one entry with that stretch's line. In the order of the days, then as the model put them.
    */
  def entries(days: Vector[(String, Vector[(Window, WorkedStretch)])]): Future[Vector[(Vector[Window], String)]] =
    val (alone, several) = days.partition(_._2.size == 1)
    several.grouped(DaysPerCall)
      .foldLeft(Future.successful(Map.empty[String, Vector[(Vector[Int], String)]])) { (prior, some) =>
        for
          done    <- prior
          grouped <- threadSummaries.dayEntries(some.map((day, own) => day -> own.map(_._2)))
        yield done ++ grouped
      }
      .map { grouped =>
        days.flatMap { (day, own) =>
          if own.size == 1 then own.map((w, worked) => Vector(w) -> worked.line)
          else grouped.getOrElse(day, Vector.empty).map((places, notes) => places.map(own(_)._1) -> notes)
        }
      }

  /** Days whose notes one call asks for: few enough to be written within the time bb gives a call between plugins. */
  private val DaysPerCall = 5

  private def writeNotes(days: Vector[(String, Vector[(Window, String)])]): Future[Unit] =
    threadSummaries.dayNotes(days.map((day, own) => day -> own.map(_._2))).map { written =>
      days.foreach((day, own) => written.get(day).foreach(store.saveDayNotes(dayKey(day, own), _)))
    }
