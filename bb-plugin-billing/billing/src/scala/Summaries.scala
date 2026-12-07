package billing

import activitycore.Window

import bbplugin.Dyn.{isDefined, number, str}
import bbplugin.{BbApi, BbSettingsHandle}
import billingcore.ToolCall

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport
import scala.util.Try

@js.native
@JSImport("node:fs", JSImport.Namespace)
private object NodeFs extends js.Object:
  def existsSync(path: String): Boolean = js.native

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

/** The agent a summary run uses: a bb provider and one of its models, optionally at a reasoning level. */
final case class ModelSelection(providerId: String, model: String, reasoningLevel: Option[String])

/** One model bb's composer offers, as `bb billing models` lists it. */
final case class ModelChoice(providerId: String, model: String, displayName: String, isDefault: Boolean)

/** One-line descriptions of windows, and the notes of each day's entry.
  *
  * The lines come from the thread-summaries plugin, which reads each thread once and keeps its context; see
  * [[ThreadSummaries]]. A stretch it has not described keeps the line billing wrote itself, when it did that. A window
  * with no line shows the user's first message in it.
  *
  * The notes are written from the day's lines the way bb's own thread-namer and recap plugins get their text: the
  * prompt runs in a throwaway hidden thread on a provider and model the user picks (the `summaryModel` setting, else
  * bb's default model), the answer is read from the thread's output, and the thread is stopped and deleted.
  */
final class Summaries(bb: BbApi, settings: BbSettingsHandle, store: Store, threadSummaries: ThreadSummaries)(using ExecutionContext):
  /** How long one run may take before it is given up. */
  private val TimeoutMs = 5 * 60_000.0

  private val PermissionPreference = Vector("auto", "accept-edits", "full")

  /** The models bb's composer offers, each with the provider that runs it. */
  def models(): Future[Vector[ModelChoice]] =
    bb.sdk.system.asInstanceOf[js.Dynamic].executionOptions().asInstanceOf[js.Promise[js.Dynamic]].toFuture.map {
      options =>
        val fallbackProvider = options.providers.asInstanceOf[js.Array[js.Dynamic]].find(p =>
          bool(p.available)
        ).map(p => str(p.id))
        options.models.asInstanceOf[js.Array[js.Dynamic]].toVector.flatMap { m =>
          Option(str(m.routeProviderId)).filter(_.nonEmpty).orElse(fallbackProvider).map(provider =>
            ModelChoice(provider, str(m.model), str(m.displayName), bool(m.isDefault))
          )
        }
    }

  /** The picked model when the setting names one as `provider/model`; else the first Haiku bb offers (summaries are
    * cheap work), else bb's default model; None when bb offers no model at all.
    */
  def selection(): Future[Option[ModelSelection]] =
    settings.get().toFuture.flatMap { s =>
      val picked    = str(s.summaryModel).trim
      val reasoning = Option(str(s.summaryReasoningLevel).trim).filter(_.nonEmpty)
      picked.split("/", 2) match
        case Array(provider, model) if provider.nonEmpty && model.nonEmpty =>
          Future.successful(Some(ModelSelection(provider, model, reasoning)))
        case _                                                             =>
          models().map(all =>
            all.find(_.model.contains("haiku")).orElse(all.find(_.isDefault)).orElse(all.headOption).map(m =>
              ModelSelection(m.providerId, m.model, reasoning)
            )
          )
    }

  /** Whether lines can be written now. */
  def available(): Future[Boolean] = threadSummaries.lines(Vector.empty).map(_ => true).recover { case _ => false }

  /** What a window says when no model has described it yet: the user's first message in it, else the agent's first
    * reply, else the thread title.
    */
  def fallbackWindow(threadTitle: String, messages: Vector[Message]): String =
    messages.find(_.speaker == Speaker.User).orElse(messages.find(_.speaker == Speaker.Agent))
      .map(m => plain(m.text).take(100)).filter(_.nonEmpty).getOrElse(threadTitle)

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
    * new notes while an unchanged day keeps its own.
    */
  def dayKey(day: String, lines: Seq[(String, String)]): String =
    s"$day|" + lines.map((key, line) => s"$key=${line.hashCode}").mkString("|")

  /** Has the thread-summaries plugin describe every stretch that has no line of billing's own, then writes, in one
    * worker run, the notes of every day that has none cached for its current lines: one paragraph per day, for the
    * client, within Zoho's 500 characters. A day with a stretch that got no line is left without notes. Fails, after
    * writing what it can, when a stretch could not be described, there is no model, the worker times out, or its
    * answer cannot be read; then stretches keep their fallback lines and days keep their joined lines.
    */
  def describe(projectId: String, stretches: Vector[Window], days: Vector[DayToNote], clock: Long => String): Future[Unit] =
    val own = store.windowSummaries(stretches.map(_.key))
    for
      failures <- threadSummaries.write(stretches.map(_.key).filterNot(own.contains))
      known    <- threadSummaries.lines(stretches.map(_.key)).map(own ++ _)
      _        <- writeNotes(projectId, days.filter(_.stretches.forall(w => known.contains(w.key))), known, clock)
      _        <- if failures.isEmpty then Future.unit else Future.failed(new RuntimeException(failures.mkString("; ")))
    yield ()

  private def writeNotes(projectId: String, days: Vector[DayToNote], lines: Map[String, String], clock: Long => String): Future[Unit] =
    val pending = days.map(d => d -> dayKey(d.day, d.stretches.map(w => w.key -> lines(w.key))))
      .filter((_, key) => store.dayNotes(key).isEmpty)
    if pending.isEmpty then Future.unit
    else
      selection().flatMap {
        case None      => Future.failed(new RuntimeException("bb offers no model to write the notes with."))
        case Some(sel) =>
          runWorker(projectId, sel, notesPrompt(pending.map(_._1), lines, clock, _)).map { output =>
            val notes = parseNotes(output, pending.map(_._1.day))
            if notes.isEmpty then throw new RuntimeException(s"The model's answer had no notes in it: ${output.take(200)}")
            pending.foreach((d, key) => notes.get(d.day).foreach(store.saveDayNotes(key, _)))
          }
      }

  /** `readsProject`: the worker runs in a checkout of the client's project and may read it. */
  private def notesPrompt(days: Vector[DayToNote], lines: Map[String, String], clock: Long => String, readsProject: Boolean): String =
    val dayItems = days.map(d => s"Day ${d.day}:\n" + d.stretches.map(w => s"  - ${clock(w.start)}: ${lines(w.key)}").mkString("\n"))
    val access   =
      if readsProject then
        "This is the client's project: when the lines leave unclear what a piece of work means for the client or their users, you may read its files (read, grep, glob) to find out, briefly. Do not change, create or delete any file, and do not run commands that change anything."
      else "Write from the lines below alone: do not use any tool."
    s"""You are writing the notes of a client's invoice. $access
       |
       |Below are days of work a developer did for the client, each with a line for every stretch of work that day. For each day, write the notes of that day's time entry as the client will read them on the invoice: one paragraph of at most 450 characters, in plain past tense, that tells what was accomplished for the client that day. Put first what the client or their users would notice; group the rest by what it was for, drop repetition, and fold work they would not notice into one plain phrase. The client pays for the work but does not read the code: never use names from the code (classes, functions, files, settings, libraries, tests) or counts of code changes; a merge request or task number may be named. Write it as the work itself, with no actor: never mention the developer, the agent, threads, tools, reviews, who asked or agreed to what, or internal steps such as rebasing, branches, worktrees, rebuilding or retrying. Leave out open questions and next steps.
       |
       |${dayItems.mkString("\n\n")}
       |
       |Answer with nothing but one JSON object: {"days": [{"day": "yyyy-MM-dd", "notes": "..."}, ...]}, with notes for every day listed.""".stripMargin

  /** The `day -> notes` of the answer's JSON object; tolerates prose or a code fence around it. */
  private def parseNotes(output: String, days: Seq[String]): Map[String, String] =
    val start = output.indexOf('{')
    val end   = output.lastIndexOf('}')
    if start < 0 || end <= start then Map.empty
    else
      Try(js.JSON.parse(output.substring(start, end + 1))).toOption
        .flatMap(_.days.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].toOption).toVector.flatMap(_.toVector)
        .flatMap { o =>
          val day = str(o.day).trim
          val n   = str(o.notes).replaceAll("\\s+", " ").trim
          Option.when(days.contains(day) && n.nonEmpty)(day -> n.take(500))
        }.toMap

  /** The least privileged permission mode `providerId` supports; the run needs no tools at all. */
  private def permissionMode(providerId: String): Future[Option[String]] =
    bb.sdk.asInstanceOf[js.Dynamic].providers.list().asInstanceOf[js.Promise[js.Array[js.Dynamic]]].toFuture
      .map { providers =>
        providers.find(p => str(p.id) == providerId).flatMap { p =>
          val supported = p.capabilities.permissionModes.asInstanceOf[js.Array[String]].toVector
          PermissionPreference.find(supported.contains)
        }
      }
      .recover { case _ => None }

  /** Where a worker runs: in a worktree of its own of the project's checkout, on the project's default branch, so
    * reading the project cannot touch any checkout of the user's; or, when the checkout has no commit to make one from
    * (a directory that is not a repository, or a repository with no commits), in the Personal project's workspace,
    * without the project's files.
    */
  private enum Workplace:
    case Worktree(projectId: String, hostId: String)
    case Personal(projectId: String)

    def readsProject: Boolean = this.isInstanceOf[Worktree]

  /** Run the prompt, given whether the worker can read the project, in a hidden thread (see [[Workplace]]) and return
    * its output. On every path the thread is stopped and deleted, and a worktree made for it removed (see
    * [[removeWorktree]]); the Personal workspace is shared, and stays.
    */
  private def runWorker(projectId: String, sel: ModelSelection, text: Boolean => String): Future[String] =
    val threads                          = bb.sdk.threads.asInstanceOf[js.Dynamic]
    def spawn(mode: Option[String], place: Workplace): Future[js.Dynamic] =
      val sources = js.Dynamic.literal("providerId" -> "explicit", "model" -> "explicit")
      val (project, environment) = place match
        case Workplace.Worktree(id, hostId) =>
          id -> js.Dynamic.literal(
            "type"      -> "host",
            "hostId"    -> hostId,
            "workspace" -> js.Dynamic.literal(
              "type"       -> "managed-worktree",
              "baseBranch" -> js.Dynamic.literal("kind" -> "default")
            )
          )
        case Workplace.Personal(id)         =>
          id -> js.Dynamic.literal("type" -> "host", "workspace" -> js.Dynamic.literal("type" -> "personal"))
      val args    = js.Dynamic.literal(
        "projectId"             -> project,
        "environment"           -> environment,
        "prompt"                -> text(place.readsProject),
        "title"                 -> "Billing summaries",
        "visibility"            -> "hidden",
        "providerId"            -> sel.providerId,
        "model"                 -> sel.model,
        "executionInputSources" -> sources
      )
      sel.reasoningLevel.foreach { level =>
        args.updateDynamic("reasoningLevel")(level)
        sources.updateDynamic("reasoningLevel")("explicit")
      }
      mode.foreach { m =>
        args.updateDynamic("permissionMode")(m)
        sources.updateDynamic("permissionMode")("explicit")
      }
      threads.spawn(args).asInstanceOf[js.Promise[js.Dynamic]].toFuture
    def dispose(id: String, place: Workplace): Future[Unit] =
      for
        _           <- threads.stop(js.Dynamic.literal("threadId" -> id)).asInstanceOf[js.Promise[js.Dynamic]].toFuture
                         .map(_ => ()).recover { case _ => () }
        environment <- threads.get(js.Dynamic.literal("threadId" -> id)).asInstanceOf[js.Promise[js.Dynamic]].toFuture
                         .map(t => Option(str(t.environmentId)).filter(_.nonEmpty)).recover { case _ => None }
        _           <- threads.delete(js.Dynamic.literal("threadId" -> id, "childThreadsConfirmed" -> true))
                         .asInstanceOf[js.Promise[js.Dynamic]].toFuture.map(_ => ())
                         .recoverWith { case _ =>
                           threads.archive(js.Dynamic.literal("threadId" -> id)).asInstanceOf[js.Promise[js.Dynamic]]
                             .toFuture.map(_ => ()).recover { case _ => () }
                         }
        _           <- environment.filter(_ => place.readsProject).fold(Future.unit)(removeWorktree)
      yield ()
    for
      mode   <- permissionMode(sel.providerId)
      place  <- workplaceOf(projectId)
      worker <- spawn(mode, place)
      id = str(worker.id)
      output <- (for
                  done <- threads.applyDynamic("wait")(js.Dynamic.literal(
                            "threadId"  -> id,
                            "event"     -> "turn/completed",
                            "timeoutMs" -> TimeoutMs
                          ))
                            .asInstanceOf[js.Promise[js.Dynamic]].toFuture
                            .recoverWith { case e =>
                              Future.failed(new RuntimeException(
                                s"The model did not answer within ${(TimeoutMs / 1000).toInt}s on ${sel.providerId}/${sel.model} (${errorMessage(e)})"
                              ))
                            }
                  _    <- Option(done.event).filter(isDefined).map(_.data) match
                            case Some(data) if str(data.status) != "completed" =>
                              val detail = Option(data.error).filter(isDefined).map(e => str(e.message)).filter(_.nonEmpty)
                              Future.failed(new RuntimeException(
                                s"The model stopped without answering (${detail.getOrElse(str(data.status))})"
                              ))
                            case _                                             => Future.unit
                  out  <-
                    threads.output(js.Dynamic.literal("threadId" -> id)).asInstanceOf[js.Promise[js.Dynamic]].toFuture
                yield Option(str(out.output)).getOrElse(""))
                  .transformWith(result => dispose(id, place).flatMap(_ => Future.fromTry(result)))
    yield output

  /** Where the project's summaries are written: a worktree on the machine of the project's default source, unless that
    * source is a checkout on this machine with no commit, which bb cannot make a worktree from.
    */
  private def workplaceOf(projectId: String): Future[Workplace] =
    val projects = bb.sdk.projects.asInstanceOf[js.Dynamic]
    projects.get(js.Dynamic.literal("projectId" -> projectId)).asInstanceOf[js.Promise[js.Dynamic]].toFuture.flatMap { p =>
      val project = if isDefined(p.project) then p.project else p
      val sources = Option(project.sources).filter(isDefined).fold(Vector.empty[js.Dynamic])(
        _.asInstanceOf[js.Array[js.Dynamic]].toVector
      )
      sources.find(s => bool(s.isDefault)).orElse(sources.headOption) match
        case None         => Future.failed(new RuntimeException(s"project $projectId has no source on a machine to run summaries in"))
        case Some(source) =>
          val path = str(source.path)
          val noCommit =
            if path.isEmpty || !NodeFs.existsSync(path) then Future.successful(false)
            else Git("-C", path, "rev-parse", "--verify", "--quiet", "HEAD^{commit}").map(_ => false).recover { case _ => true }
          noCommit.flatMap {
            case false => Future.successful(Workplace.Worktree(projectId, str(source.hostId)))
            case true  => personalProject().map(Workplace.Personal.apply)
          }
    }

  /** The id of bb's Personal project, the only one whose threads may use the personal workspace. */
  private def personalProject(): Future[String] =
    bb.sdk.projects.list(js.Dynamic.literal("includePersonal" -> true)).toFuture.flatMap { all =>
      all.toVector.find(p => str(p.kind) == "personal").map(p => str(p.id)) match
        case Some(id) => Future.successful(id)
        case None     => Future.failed(new RuntimeException("bb has no Personal project to write summaries in"))
    }

  /** How long the removal of a worker's worktree is waited for before its branch is deleted. */
  private val TeardownWaitMs = 30_000

  /** Removes a worker's worktree, then the branch bb made for it when the worker left no commits on it: bb's removal
    * keeps the branch, and one per summary run would pile up in the client's repository. A branch with commits of its
    * own, a repository this machine cannot reach, or a removal that does not finish in [[TeardownWaitMs]] leaves the
    * branch as it is, and says so in the log.
    */
  private def removeWorktree(environmentId: String): Future[Unit] =
    val environments = bb.sdk.environments.asInstanceOf[js.Dynamic]
    def read(): Future[js.Dynamic] =
      environments.get(js.Dynamic.literal("environmentId" -> environmentId)).asInstanceOf[js.Promise[js.Dynamic]]
        .toFuture.map(r => if isDefined(r.environment) then r.environment else r)
    def removed(waitedMs: Int): Future[Boolean] =
      read().flatMap { e =>
        if str(e.status) == "destroyed" then Future.successful(true)
        else if waitedMs >= TeardownWaitMs then Future.successful(false)
        else after(1000).flatMap(_ => removed(waitedMs + 1000))
      }
    def keep(why: String): Unit = bb.log.info(s"kept the branch of summary worktree $environmentId: $why")
    (for
      env    <- read()
      branch  = str(env.branchName)
      // bb starts the branch from the default branch, or from its remote one when the local one has nothing newer.
      bases   = Vector(str(env.defaultBranch), str(env.mergeBaseBranch)).filter(_.nonEmpty).distinct
      gitDir <- Option(str(env.path)).filter(_.nonEmpty)
                  .fold(Future.successful(Option.empty[String]))(path =>
                    Git("-C", path, "rev-parse", "--path-format=absolute", "--git-common-dir").map(Some(_))
                      .recover { case _ => None }
                  )
      _      <- environments.delete(js.Dynamic.literal("environmentId" -> environmentId))
                  .asInstanceOf[js.Promise[js.Dynamic]].toFuture
      gone   <- removed(0)
      _      <- (gitDir, Option(branch).filter(_.nonEmpty)) match
                  case (Some(dir), Some(name)) if gone =>
                    val ref = s"refs/heads/$name"
                    (for
                      tip <- Git("--git-dir", dir, "rev-parse", ref)
                      _   <- bases.foldLeft(Future.failed[Unit](new RuntimeException(s"it has commits of its own")))(
                               (found, base) =>
                                 found.recoverWith { case _ =>
                                   Git("--git-dir", dir, "merge-base", "--is-ancestor", tip, base).map(_ => ())
                                 }
                             ).recoverWith { case _ => Future.failed(new RuntimeException("it has commits of its own")) }
                      // Deleted only if it still points where it was read: nothing moved it meanwhile.
                      _   <- Git("--git-dir", dir, "update-ref", "-d", ref, tip)
                    yield ()).recover { case e => keep(errorMessage(e)) }
                  case (None, _)                    => Future.successful(keep("its repository is not on this machine"))
                  case (_, None)                    => Future.unit
                  case _                            => Future.successful(keep("its worktree was not removed in time"))
    yield ()).recover { case e => keep(errorMessage(e)) }

  private def after(ms: Int): Future[Unit] =
    val promise = scala.concurrent.Promise[Unit]()
    val _       = js.timers.setTimeout(ms.toDouble)(promise.success(()))
    promise.future
