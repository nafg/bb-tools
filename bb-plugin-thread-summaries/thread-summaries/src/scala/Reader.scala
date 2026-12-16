package threadsummaries

import bbplugin.*
import bbplugin.Dyn.{isDefined, number, str}
import threadsummariescore.*

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** A thread as the plugin describes it.
  *
  * @param originPluginId
  *   the plugin that started it, when bb says one did
  * @param startedFrom
  *   for a hidden thread, the thread it does work for: a workflow worker's owner, or the thread a side chat was
  *   opened from. A hidden thread without one is bb's own worker (recap, billing, an automation).
  */
final case class ThreadInfo(
  id: String,
  title: String,
  projectId: String,
  parentThreadId: Option[String],
  hidden: Boolean,
  originPluginId: Option[String],
  startedFrom: Option[String],
  archivedAt: Option[Long],
  createdAt: Long,
  updatedAt: Long):
  /** Whether it holds work the user set going, as opposed to bb's own workers. */
  def isUsers: Boolean = !hidden || startedFrom.nonEmpty

  /** The thread whose brief is context for this one's. */
  def contextThreadId: Option[String] = parentThreadId.orElse(startedFrom)

object ThreadInfo:
  def of(row: js.Dynamic): ThreadInfo =
    def id(value: js.Dynamic) = Option(str(value)).filter(_.nonEmpty)
    ThreadInfo(
      str(row.id),
      Seq(str(row.title), str(row.titleFallback)).find(_.nonEmpty).getOrElse(str(row.id)),
      str(row.projectId),
      id(row.parentThreadId),
      str(row.visibility) == "hidden",
      id(row.originPluginId),
      id(row.lifecycleOwnerThreadId).orElse(id(row.sourceThreadId)),
      number(row.archivedAt).map(_.toLong),
      number(row.createdAt).map(_.toLong).getOrElse(0L),
      number(row.updatedAt).map(_.toLong).getOrElse(0L)
    )

/** Reads each thread's events once, in order past a stored cursor, and keeps them as rendered entries. */
final class Reader(bb: BbApi, store: Store)(using ExecutionContext):
  private val Types     = js.Array("client/turn/requested", "item/completed")
  private val PageLimit = 100 // the most bb serves per request

  /** Each thread's latest read; a new read starts after it, so reads of one thread never overlap. */
  private val reads = scala.collection.mutable.Map.empty[String, Future[Unit]]

  /** Every thread, hidden ones included, archived or not. */
  def threads(): Future[Vector[ThreadInfo]] =
    def page(archived: Boolean, offset: Int): Future[Vector[ThreadInfo]] =
      bb.sdk.threads
        .list(js.Dynamic.literal("archived" -> archived, "includeHidden" -> true, "limit" -> 200, "offset" -> offset))
        .toFuture
        .flatMap { rows =>
          val infos = rows.toVector.map(ThreadInfo.of)
          if rows.length >= 200 then page(archived, offset + 200).map(infos ++ _) else Future.successful(infos)
        }
    page(archived = false, 0).zip(page(archived = true, 0)).map(_ ++ _)

  /** Reads the thread's new events; resolves once they are stored. */
  def sync(info: ThreadInfo): Future[Unit] =
    val next = reads.getOrElse(info.id, Future.unit).recover { case _ => () }.flatMap(_ => readPages(info))
    reads.update(info.id, next)
    next

  private def readPages(info: ThreadInfo): Future[Unit] =
    val request = js.Dynamic.literal("threadId" -> info.id, "types" -> Types, "order" -> "asc", "limit" -> PageLimit.toString)
    store.cursor(info.id).foreach(seq => request.updateDynamic("afterSeq")(seq.toString))
    bb.sdk.threads.events.list(request).toFuture.flatMap { rows =>
      rows.lastOption.foreach { last =>
        val entries = rows.toVector.flatMap(row => activity(info, row)).map(a => StoredEntry(a.seq, a.at, Activity.render(a)))
        store.append(info.id, entries, number(last.seq).map(_.toLong).getOrElse(0L))
      }
      if rows.length >= PageLimit then readPages(info) else Future.unit
    }

  private def activity(info: ThreadInfo, row: js.Dynamic): Option[Activity] =
    for
      seq <- number(row.seq).map(_.toLong)
      at  <- number(row.createdAt).map(_.toLong)
      a   <- str(row.`type`) match
               case "client/turn/requested" => message(info, seq, at, row.data)
               case "item/completed"        => work(row.data.item).map(w => Activity.Done(seq, at, w, nested(row.data.item)))
               case _                       => None
    yield a

  private def message(info: ThreadInfo, seq: Long, at: Long, data: js.Dynamic): Option[Activity] =
    val text = data.input.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].fold("")(
      _.iterator.filter(b => str(b.`type`) == "text").map(b => str(b.text)).mkString
    ).trim
    val startsThread = isDefined(data.target) && str(data.target.kind) == "thread-start"
    val spawned      = startsThread && str(data.source) == "spawn"
    val from =
      Option(str(data.senderThreadId)).filter(_.nonEmpty).map(Sender.Thread(_))
        .orElse(Option.when(str(data.initiator) == "system")(Sender.Bb(Option(str(data.systemMessageKind)).filter(_.nonEmpty).getOrElse("system"))))
        .orElse(Option(str(data.originPluginId)).filter(_.nonEmpty).map(Sender.Plugin(_)))
        // Before bb stamped a plugin's first message, only the thread said which plugin started it.
        .orElse(Option.when(startsThread)(info.originPluginId.filter(activitycore.PluginThreads.startsThreadsByItself).map(Sender.Plugin(_))).flatten)
        .orElse(Option.when(text.startsWith("[bb "))(Sender.Bb(text.drop(4).takeWhile(c => c != ' ' && c != ']'))))
        // The first message of a spawned thread is stamped as the user's; it is the parent's, or the workflow owner's.
        .orElse(Option.when(spawned)(info.contextThreadId.map(Sender.Thread(_))).flatten)
        .getOrElse(Sender.User)
    Option.when(text.nonEmpty)(Activity.Message(seq, at, from, text))

  /** A subagent's work; background shell tasks also name a parent, but they are the turn's own. */
  private def nested(item: js.Dynamic): Boolean =
    str(item.parentToolCallId).nonEmpty && str(item.`type`) != "backgroundTask"

  private def json(value: js.Dynamic): String =
    if isDefined(value) then js.JSON.stringify(value) else ""

  private def strings(value: js.Dynamic): Vector[String] =
    value.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].fold(Vector.empty[String])(_.toVector.map { v =>
      if js.typeOf(v) == "string" then v.asInstanceOf[String]
      else Seq(str(v.text), str(v.step), str(v.title), str(v.content), str(v.path)).find(_.nonEmpty).getOrElse(json(v))
    })

  /** What the item did, or None for what a summary leaves out: reasoning, file reads, the user's own echoed message,
    * compactions, images viewed, and converse's wait for more speech, which is listening.
    */
  private def work(item: js.Dynamic): Option[Work] =
    str(item.`type`) match
      case "agentMessage"     => Option(str(item.text)).filter(_.trim.nonEmpty).map(Work.Reply(_))
      case "commandExecution" =>
        val command = str(item.command)
        Some(Work.Command(command, Option.when(Activity.Evidence.findFirstIn(command).isDefined)(str(item.aggregatedOutput))))
      case "toolCall" if !str(item.tool).endsWith("converse_wait_for_more_speech") =>
        Some(Work.Tool(Seq(str(item.server), str(item.tool)).filter(_.nonEmpty).mkString("/"), json(item.arguments)))
      case "fileChange"       => Some(Work.Edit(strings(item.changes)))
      case "webSearch"        => Some(Work.WebSearch((strings(item.queries) :+ str(item.query)).filter(_.nonEmpty).mkString("; ")))
      case "webFetch"         => Some(Work.WebFetch(str(item.url)))
      case "delegation"       => Some(Work.Subagent(str(item.label), str(item.summary)))
      case "planSteps"        => Some(Work.Plan(strings(item.steps)))
      case _                  => None
