package agentmail

import agentmailcore.{
  ClientProjects,
  DraftAttachment,
  DraftView,
  EmailAddress,
  EmailSide,
  EmailText,
  KnownEmailThread,
  SenderAuthentication,
  UnthreadedReply
}
import bbplugin.*

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.JSConverters.*
import scala.scalajs.js.annotation.JSExportTopLevel

given ExecutionContext = ExecutionContext.parasitic

private def str(value: js.Dynamic): String =
  value.asInstanceOf[js.UndefOr[Any]].fold("")(v => if v == null then "" else v.toString)

private def strArray(value: js.Dynamic): List[String] =
  if Dyn.isDefined(value) then value.asInstanceOf[js.Array[String]].toList else Nil

/** A message's plain text, whole: its text body, else its preview. Empty when it has neither. */
private def wholeText(m: js.Dynamic): String =
  Seq(str(m.text), str(m.preview)).find(_.nonEmpty).getOrElse("")

/** See [[EmailText.newPart]]. */
private def newText(m: js.Dynamic): (String, Boolean) =
  EmailText.newPart(wholeText(m), str(m.extracted_text))

/** See [[SenderAuthentication.warning]], with AgentMail's SPF, DKIM and DMARC results for `m`, those it recorded. */
private def authenticationWarning(m: js.Dynamic): Option[String] =
  val results = m.authentication_results
  val verdicts =
    if !Dyn.isDefined(results) then Nil
    else
      List("SPF" -> results.spf, "DKIM" -> results.dkim, "DMARC" -> results.dmarc).collect {
        case (mechanism, verdict) if str(verdict).nonEmpty => mechanism -> str(verdict)
      }
  SenderAuthentication.warning(strArray(m.labels), verdicts)

private def toBase64(content: String, encoding: String): String =
  if encoding == "base64" then content
  else js.Dynamic.global.Buffer.from(content, "utf8").applyDynamic("toString")("base64").asInstanceOf[String]

private def basename(path: String): String = path.split('/').last

/** An AgentMail draft object as an agent reads it. */
private def draftView(d: js.Dynamic): DraftView =
  DraftView(
    draftId = str(d.draft_id),
    to = strArray(d.to),
    cc = strArray(d.cc),
    bcc = strArray(d.bcc),
    subject = str(d.subject),
    text = str(d.text),
    html = str(d.html),
    attachments = d.attachments
      .asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
      .fold(List.empty[DraftAttachment])(_.toList.map(a => DraftAttachment(str(a.filename), str(a.attachment_id)))),
    inReplyTo = str(d.in_reply_to)
  )

private def clientFromSettings(settings: BbSettingsHandle)(using ExecutionContext): Future[AgentMailClient] =
  settings.get().toFuture.flatMap { s =>
    val apiKey = str(s.apiKey)
    val inbox  = str(s.inbox)
    if apiKey.isEmpty || inbox.isEmpty then
      Future.failed(AgentMailException("plugin not configured: set apiKey and inbox in the AgentMail plugin settings"))
    else Future.successful(AgentMailClient(apiKey, inbox))
  }

/** The host the invoking thread's environment lives on; undefined = the server's own host. */
private def invokingHostId(bb: BbApi, ctx: js.Dynamic)(using ExecutionContext): Future[js.UndefOr[String]] =
  ctx.threadId.asInstanceOf[js.UndefOr[String]].fold(Future.successful(js.undefined: js.UndefOr[String])) { tid =>
    bb.sdk.threads.get(js.Dynamic.literal("threadId" -> tid)).toFuture.flatMap { thread =>
      val envId = thread.environmentId.asInstanceOf[String | Null]
      if envId == null then Future.successful(js.undefined)
      else
        bb.sdk.environments
          .get(js.Dynamic.literal("environmentId" -> envId))
          .toFuture
          .map(env => env.hostId.asInstanceOf[String]: js.UndefOr[String])
    }
  }

private def readAttachments(bb: BbApi, hostId: js.UndefOr[String], paths: List[String])(using
    ExecutionContext
): Future[js.Array[js.Any]] =
  paths.foldLeft(Future.successful(js.Array[js.Any]())) { (acc, path) =>
    acc.flatMap { collected =>
      val args = js.Dynamic.literal("path" -> path)
      hostId.foreach(h => args.updateDynamic("hostId")(h))
      bb.sdk.files.read(args).toFuture.map { file =>
        val attachment = js.Dynamic.literal(
          "filename" -> basename(path),
          "content"  -> toBase64(file.content.asInstanceOf[String], str(file.contentEncoding))
        )
        file.mimeType.asInstanceOf[js.UndefOr[String]].foreach(m => attachment.updateDynamic("content_type")(m))
        val _ = collected.push(attachment)
        collected
      }
    }
  }

/** All open panels and header icons listen on this channel; any change to a
  * thread's email state (draft filed/updated/sent/discarded, mail delivered)
  * publishes { type: "changed", threadId } so they refetch. A change to one
  * draft also names it as `draftId`, for the draft cards in chat.
  */
private def publishChanged(bb: BbApi, bbThreadId: String): Unit =
  bb.realtime.publish("agentmail", js.Dynamic.literal("type" -> "changed", "threadId" -> bbThreadId))

private def publishDraftChanged(bb: BbApi, bbThreadId: String, draftId: String): Unit =
  bb.realtime.publish(
    "agentmail",
    js.Dynamic.literal("type" -> "changed", "threadId" -> bbThreadId, "draftId" -> draftId)
  )

@JSExportTopLevel("default")
def plugin(bb: BbApi): js.Promise[Unit] =
  val db = bb.storage.database()
  bb.storage.migrate(
    db,
    js.Array(
      """CREATE TABLE IF NOT EXISTS email_threads (
        |  agentmail_thread_id TEXT PRIMARY KEY,
        |  bb_thread_id TEXT NOT NULL,
        |  last_message_id TEXT,
        |  subject TEXT,
        |  counterparty TEXT,
        |  created_at INTEGER NOT NULL DEFAULT (unixepoch())
        |)""".stripMargin,
      """CREATE TABLE IF NOT EXISTS delivered_messages (
        |  message_id TEXT PRIMARY KEY,
        |  delivered_at INTEGER NOT NULL DEFAULT (unixepoch())
        |)""".stripMargin,
      "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT NOT NULL)",
      """CREATE TABLE IF NOT EXISTS drafts (
        |  draft_id TEXT PRIMARY KEY,
        |  bb_thread_id TEXT NOT NULL,
        |  created_at INTEGER NOT NULL DEFAULT (unixepoch())
        |)""".stripMargin,
      // A JSON array of bare addresses; NULL for threads recorded before it existed.
      "ALTER TABLE email_threads ADD COLUMN correspondents TEXT",
      // The user's clients: `client` is a ClientProjects.key, an address or a domain.
      """CREATE TABLE IF NOT EXISTS client_projects (
        |  client TEXT PRIMARY KEY,
        |  project_id TEXT NOT NULL
        |)""".stripMargin,
      // NULL while the draft awaits review; 'sent' or 'discarded' once the user settled it.
      "ALTER TABLE drafts ADD COLUMN outcome TEXT",
      "ALTER TABLE drafts ADD COLUMN settled_at INTEGER",
      // A sent draft's Rpc.cardSummary as JSON: AgentMail no longer has the draft.
      "ALTER TABLE drafts ADD COLUMN sent_summary TEXT",
      // The email thread a reply draft replies in; NULL for a draft that starts a conversation.
      "ALTER TABLE drafts ADD COLUMN email_thread_id TEXT",
      // See Unanswered. Times are unix seconds. `message_id` is the newest message from someone else, which
      // `received_at` and `snippet` describe; `waiting_since` is when the first one since the last reply came.
      """CREATE TABLE IF NOT EXISTS unanswered (
        |  agentmail_thread_id TEXT PRIMARY KEY,
        |  message_id TEXT NOT NULL,
        |  sender TEXT NOT NULL,
        |  subject TEXT NOT NULL,
        |  snippet TEXT NOT NULL,
        |  received_at INTEGER NOT NULL,
        |  waiting_since INTEGER NOT NULL,
        |  dismissed_by TEXT,
        |  dismissed_reason TEXT,
        |  dismissed_at INTEGER
        |)""".stripMargin
    )
  )

  val settings = bb.settings.define(
    js.Dynamic.literal(
      "apiKey" -> js.Dynamic.literal(
        "type"   -> "string",
        "label"  -> "AgentMail API key",
        "secret" -> true
      ),
      "inbox" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "Inbox address (e.g. you@agentmail.to)",
        "default" -> ""
      ),
      "ownAddresses" -> js.Dynamic.literal(
        "type"    -> "string",
        "label"   -> "Your own email addresses, separated by commas (an email from one counts as your reply)",
        "default" -> ""
      ),
      "pollMinutes" -> js.Dynamic.literal(
        "type"    -> "select",
        "label"   -> "Poll interval in minutes (reload plugin after changing)",
        "options" -> js.Array("1", "2", "5", "10", "15"),
        "default" -> "5"
      )
    )
  )

  Cli.register(bb, settings, db)
  Tools.register(bb, settings, db)
  Rpc.register(bb, settings, db)

  settings.get().toFuture.map { s =>
    if str(s.apiKey).isEmpty || str(s.inbox).isEmpty then
      bb.status.needsConfiguration(
        "Set the AgentMail API key and inbox address in the plugin settings, then reload the plugin."
      )
    else
      // Mail arriving from configuration time onward is delivered; older mail is
      // ignored so configuring against a full inbox doesn't flood bb with threads.
      Poller.ensureCursor(db)
    val minutes = str(s.pollMinutes).toIntOption.filter(_ > 0).getOrElse(5)
    val cron    = if minutes == 1 then "* * * * *" else s"*/$minutes * * * *"
    bb.background.schedule("poll", cron, () => Poller.poll(bb, settings, db).toJSPromise)
  }.toJSPromise

private object Mapping:
  def lookup(db: SqliteDb, agentmailThreadId: String): Option[js.Dynamic] =
    db.prepare("SELECT * FROM email_threads WHERE agentmail_thread_id = ?")
      .get(agentmailThreadId)
      .toOption

  /** Records a new email thread, or for a known one, only its new last message. `correspondents` are bare addresses. */
  def record(
      db: SqliteDb,
      agentmailThreadId: String,
      bbThreadId: String,
      lastMessageId: String,
      subject: String,
      counterparty: String,
      correspondents: List[String]
  ): Unit =
    val _ = db
      .prepare(
        """INSERT INTO email_threads
          |  (agentmail_thread_id, bb_thread_id, last_message_id, subject, counterparty, correspondents)
          |VALUES (?, ?, ?, ?, ?, ?)
          |ON CONFLICT (agentmail_thread_id)
          |DO UPDATE SET last_message_id = excluded.last_message_id""".stripMargin
      )
      .run(agentmailThreadId, bbThreadId, lastMessageId, subject, counterparty, js.JSON.stringify(correspondents.toJSArray))

  /** Points a recorded email thread at another bb thread; later messages in it are delivered there. */
  def reassign(db: SqliteDb, agentmailThreadId: String, bbThreadId: String): Unit =
    val _ = db
      .prepare("UPDATE email_threads SET bb_thread_id = ? WHERE agentmail_thread_id = ?")
      .run(bbThreadId, agentmailThreadId)

  /** Points every email thread recorded for bb thread `from` at bb thread `to`. */
  def reassignAll(db: SqliteDb, from: String, to: String): Unit =
    val _ = db.prepare("UPDATE email_threads SET bb_thread_id = ? WHERE bb_thread_id = ?").run(to, from)

  def recordLastMessage(db: SqliteDb, agentmailThreadId: String, lastMessageId: String): Unit =
    val _ = db
      .prepare("UPDATE email_threads SET last_message_id = ? WHERE agentmail_thread_id = ?")
      .run(lastMessageId, agentmailThreadId)

  /** Every recorded email thread. Its correspondents include its counterparty, the only one known for a thread
    * recorded before correspondents were kept.
    */
  def known(db: SqliteDb): List[KnownEmailThread] =
    db.prepare("SELECT * FROM email_threads").all().toList.map { row =>
      val stored = str(row.correspondents)
      val correspondents =
        if stored.isEmpty then Nil else js.JSON.parse(stored).asInstanceOf[js.Array[String]].toList
      KnownEmailThread(
        agentmailThreadId = str(row.agentmail_thread_id),
        bbThreadId = str(row.bb_thread_id),
        subject = str(row.subject),
        correspondents = (correspondents ++ EmailAddress.bare(str(row.counterparty))).toSet,
        createdAt = str(row.created_at).toLongOption.getOrElse(0L)
      )
    }

/** Email threads whose newest message is someone else's, so that they may be waiting for a reply. A row goes when the
  * user's side replies. One marked as needing no reply stays, with `dismissed_by` "user" or "agent", until someone
  * else writes again.
  */
private object Unanswered:
  private val SnippetLength      = 200
  private val UrgentAfterSeconds = 24 * 60 * 60
  private val DismissedShown     = 30

  private def nowSeconds: Double = Math.floor(js.Date.now() / 1000)

  /** Records a message from someone else, given whole. Recording the same message again changes nothing. */
  def received(db: SqliteDb, full: js.Dynamic): Unit =
    val timestamp  = js.Date.parse(str(full.timestamp))
    val receivedAt = if timestamp.isNaN then nowSeconds else Math.floor(timestamp / 1000)
    val _ = db
      .prepare(
        """INSERT INTO unanswered
          |  (agentmail_thread_id, message_id, sender, subject, snippet, received_at, waiting_since)
          |VALUES (?, ?, ?, ?, ?, ?, ?)
          |ON CONFLICT (agentmail_thread_id) DO UPDATE SET
          |  message_id = excluded.message_id,
          |  sender = excluded.sender,
          |  subject = excluded.subject,
          |  snippet = excluded.snippet,
          |  received_at = excluded.received_at,
          |  waiting_since = CASE WHEN dismissed_by IS NULL THEN waiting_since ELSE excluded.waiting_since END,
          |  dismissed_by = NULL,
          |  dismissed_reason = NULL,
          |  dismissed_at = NULL
          |WHERE message_id <> excluded.message_id""".stripMargin
      )
      .run(
        str(full.thread_id),
        str(full.message_id),
        str(full.selectDynamic("from")),
        str(full.subject),
        newText(full)._1.split("\\s+").filter(_.nonEmpty).mkString(" ").take(SnippetLength),
        receivedAt,
        receivedAt
      )

  /** The user's side replied in the email thread. */
  def answered(db: SqliteDb, agentmailThreadId: String): Unit =
    val _ = db.prepare("DELETE FROM unanswered WHERE agentmail_thread_id = ?").run(agentmailThreadId)

  /** Whether `messageId` is the message the email thread is waiting for a reply to. */
  def isWaitingOn(db: SqliteDb, agentmailThreadId: String, messageId: String): Boolean =
    db.prepare("SELECT 1 FROM unanswered WHERE agentmail_thread_id = ? AND message_id = ? AND dismissed_by IS NULL")
      .get(agentmailThreadId, messageId)
      .isDefined

  /** Marks the email thread as needing no reply. Left when `messageId` is not the message it is waiting on, as when a
    * newer one came that whoever is marking it may not have seen.
    */
  def dismiss(
      bb: BbApi,
      db: SqliteDb,
      agentmailThreadId: String,
      messageId: String,
      by: String,
      reason: Option[String]
  ): Either[String, String] =
    if !isWaitingOn(db, agentmailThreadId, messageId) then
      Left(
        s"nothing changed: email thread $agentmailThreadId is not waiting for a reply to message $messageId. It was " +
          "answered or marked already, or a newer message came in (see `bb agentmail unanswered`)."
      )
    else
      val _ = db
        .prepare(
          "UPDATE unanswered SET dismissed_by = ?, dismissed_reason = ?, dismissed_at = ? WHERE agentmail_thread_id = ?"
        )
        .run(by, reason.orNull, nowSeconds, agentmailThreadId)
      publish(bb, db, agentmailThreadId)
      Right(s"Email thread $agentmailThreadId is marked as needing no reply. A new message from them undoes that.")

  /** Undoes [[dismiss]]. */
  def reopen(bb: BbApi, db: SqliteDb, agentmailThreadId: String): Unit =
    val _ = db
      .prepare(
        "UPDATE unanswered SET dismissed_by = NULL, dismissed_reason = NULL, dismissed_at = NULL WHERE agentmail_thread_id = ?"
      )
      .run(agentmailThreadId)
    publish(bb, db, agentmailThreadId)

  def publish(bb: BbApi, db: SqliteDb, agentmailThreadId: String): Unit =
    publishChanged(bb, Mapping.lookup(db, agentmailThreadId).fold("")(row => str(row.bb_thread_id)))

  /** The email threads waiting for a reply, the longest wait first. */
  def waiting(db: SqliteDb): List[js.Dynamic] =
    db.prepare("SELECT * FROM unanswered WHERE dismissed_by IS NULL ORDER BY waiting_since").all().toList

  /** The email threads last marked as needing no reply, the latest first. */
  def dismissed(db: SqliteDb): List[js.Dynamic] =
    db.prepare("SELECT * FROM unanswered WHERE dismissed_by IS NOT NULL ORDER BY dismissed_at DESC LIMIT ?")
      .all(DismissedShown)
      .toList

  def isUrgent(row: js.Dynamic): Boolean =
    str(row.waiting_since).toDoubleOption.exists(_ <= nowSeconds - UrgentAfterSeconds)

/** The user's clients: addresses and domains, each listed as a client of one project. */
private object Clients:
  /** Client key -> project id. */
  def all(db: SqliteDb): Map[String, String] =
    db.prepare("SELECT * FROM client_projects").all().toList.map(row => str(row.client) -> str(row.project_id)).toMap

  def set(db: SqliteDb, client: String, projectId: String): Unit =
    val _ = db
      .prepare(
        """INSERT INTO client_projects (client, project_id) VALUES (?, ?)
          |ON CONFLICT (client) DO UPDATE SET project_id = excluded.project_id""".stripMargin
      )
      .run(client, projectId)

  /** Whether the client was listed. */
  private def delete(db: SqliteDb, client: String): Boolean =
    str(db.prepare("DELETE FROM client_projects WHERE client = ?").run(client).changes).toIntOption.exists(_ > 0)

  /** Every listed client with its project's name, one per line. */
  def describe(bb: BbApi, db: SqliteDb)(using ExecutionContext): Future[String] =
    listProjects(bb).map { projects =>
      val listed = all(db).toList.sortBy(_._1)
      if listed.isEmpty then "No clients listed."
      else
        listed.map { (client, projectId) =>
          val name = projects.find(p => str(p.id) == projectId).fold("(project no longer exists)")(p => str(p.name))
          s"$client  project=$name ($projectId)"
        }.mkString("\n")
    }

  /** Lists `entry` (an address or domain) as a client of `project` (an id or name), replacing any project it had.
    * Left explains why it could not.
    */
  def add(bb: BbApi, db: SqliteDb, entry: String, project: String)(using
      ExecutionContext
  ): Future[Either[String, String]] =
    ClientProjects.key(entry) match
      case None => Future.successful(Left(s"not an email address or a domain: $entry"))
      case Some(client) =>
        listProjects(bb).map { projects =>
          resolveProject(projects, project).map { target =>
            set(db, client, str(target.id))
            s"$client is listed as a client of ${str(target.name)}."
          }
        }

  /** Stops listing `entry` as a client. Left when it was not listed. */
  def remove(db: SqliteDb, entry: String): Either[String, String] =
    ClientProjects.key(entry) match
      case Some(client) if delete(db, client) => Right(s"$client is no longer listed as a client.")
      case _                                  => Left(s"$entry is not listed as a client (see `bb agentmail clients`)")

/** bb's projects, the personal project included. */
private def listProjects(bb: BbApi)(using ExecutionContext): Future[List[js.Dynamic]] =
  bb.sdk.projects.list(js.Dynamic.literal("includePersonal" -> true)).toFuture.map(_.toList)

/** Starts a thread in `projectId`, in the project's default environment, with `prompt` as its first message. Returns
  * its id.
  */
private def spawnThread(bb: BbApi, projectId: String, title: String, prompt: String)(using
    ExecutionContext
): Future[String] =
  bb.sdk.threads
    .spawn(
      js.Dynamic.literal(
        "projectId"   -> projectId,
        "environment" -> js.Dynamic.literal("type" -> "project-default"),
        "prompt"      -> prompt,
        "title"       -> title
      )
    )
    .toFuture
    .map(spawned => str(spawned.id))

/** The title of a thread started for an email thread. */
private def emailThreadTitle(subject: String, from: String): String =
  if subject.nonEmpty then s"Email: $subject" else s"Email from $from"

/** The project `idOrName` names: by id, else by name ignoring case. Left explains why none was found. */
private def resolveProject(projects: List[js.Dynamic], idOrName: String): Either[String, js.Dynamic] =
  projects.find(p => str(p.id) == idOrName) match
    case Some(project) => Right(project)
    case None =>
      projects.filter(p => str(p.name).equalsIgnoreCase(idOrName)) match
        case List(project) => Right(project)
        case Nil           => Left(s"no project named or with id $idOrName (see `bb project list`)")
        case several =>
          Left(s"several projects are named $idOrName; give one of their ids: ${several.map(p => str(p.id)).mkString(", ")}")

/** The drafts filed from bb threads. A draft is pending until the user sends
  * or discards it; its row then stays, with its `outcome`.
  */
private object Drafts:
  /** The draft whatever its outcome. */
  def find(db: SqliteDb, draftId: String): Option[js.Dynamic] =
    db.prepare("SELECT * FROM drafts WHERE draft_id = ?").get(draftId).toOption

  /** The pending draft, or why there is none. */
  def pending(db: SqliteDb, draftId: String): Either[String, js.Dynamic] =
    find(db, draftId) match
      case None => Left(s"unknown draft: $draftId")
      case Some(row) =>
        str(row.outcome) match
          case ""      => Right(row)
          case outcome => Left(s"draft $draftId was already $outcome")

  def pendingFor(db: SqliteDb, bbThreadId: String): List[js.Dynamic] =
    db.prepare("SELECT * FROM drafts WHERE bb_thread_id = ? AND outcome IS NULL ORDER BY created_at")
      .all(bbThreadId)
      .toList

  def allPending(db: SqliteDb): List[js.Dynamic] =
    db.prepare("SELECT * FROM drafts WHERE outcome IS NULL ORDER BY created_at").all().toList

  /** The pending drafts that reply in the email thread, whichever bb thread filed them. */
  def pendingReplies(db: SqliteDb, agentmailThreadId: String): List[js.Dynamic] =
    db.prepare("SELECT * FROM drafts WHERE email_thread_id = ? AND outcome IS NULL ORDER BY created_at")
      .all(agentmailThreadId)
      .toList

  /** `replyingIn` is the email thread a reply draft replies in. */
  def record(db: SqliteDb, draftId: String, bbThreadId: String, replyingIn: Option[String]): Unit =
    val _ = db
      .prepare("INSERT OR IGNORE INTO drafts (draft_id, bb_thread_id, email_thread_id) VALUES (?, ?, ?)")
      .run(draftId, bbThreadId, replyingIn.orNull)

  def markSent(db: SqliteDb, draftId: String, summary: js.Any): Unit =
    val _ = db
      .prepare("UPDATE drafts SET outcome = 'sent', settled_at = unixepoch(), sent_summary = ? WHERE draft_id = ?")
      .run(js.JSON.stringify(summary), draftId)

  def markDiscarded(db: SqliteDb, draftId: String): Unit =
    val _ = db
      .prepare("UPDATE drafts SET outcome = 'discarded', settled_at = unixepoch() WHERE draft_id = ?")
      .run(draftId)

  /** Forgets a draft deleted outside bb, whose outcome is unknown. */
  def remove(db: SqliteDb, draftId: String): Unit =
    val _ = db.prepare("DELETE FROM drafts WHERE draft_id = ?").run(draftId)

/** Draft-filing flows shared by the native tools and the CLI. Nothing here
  * sends email: tools and CLI can only create and revise AgentMail drafts,
  * and only the user's Send button in the Email panel (the sendDraft rpc)
  * actually sends. Left is an error explanation; Right is a report for the
  * agent.
  */
private object Outbound:
  private def draftBase(body: String, attachments: js.Array[js.Any]): js.Dynamic =
    val payload = js.Dynamic.literal()
    EmailBody.set(payload, body)
    if attachments.nonEmpty then payload.updateDynamic("attachments")(attachments)
    payload

  private def filedReport(draftId: String, hash: String, inThread: Boolean): String =
    if inThread then
      s"""Filed email draft $draftId for the user's review. NOT SENT — only the user can send it, from the Email panel; never tell the user it was sent.
         |Hash: $hash
         |The user may edit it in the Email panel. To see it as it is now, call agentmail_read_draft with draft $draftId. To revise it, call agentmail_update_draft with draft $draftId and the hash of the version you are revising; it is refused if the draft changed since.
         |To give the user a one-click way to open the review, include this directive on its own line in your reply: ::agentmail{draft="$draftId"}
         |You will receive a message in this thread if the user sends the draft.""".stripMargin
    else
      s"""Filed email draft $draftId. NOT SENT — not invoked from a bb thread, so the draft can only be reviewed and sent from the AgentMail console.
         |Hash: $hash""".stripMargin

  def fileSend(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      to: List[String],
      cc: List[String],
      subject: String,
      body: String,
      attach: List[String],
      ctx: js.Dynamic
  )(using ExecutionContext): Future[Either[String, String]] =
    if to.isEmpty then Future.successful(Left("to must contain at least one recipient address"))
    else
      for
        client      <- clientFromSettings(settings)
        hostId      <- invokingHostId(bb, ctx)
        attachments <- readAttachments(bb, hostId, attach)
        payload = draftBase(body, attachments)
        _       = payload.updateDynamic("to")(to.toJSArray)
        _       = if cc.nonEmpty then payload.updateDynamic("cc")(cc.toJSArray)
        _       = if subject.nonEmpty then payload.updateDynamic("subject")(subject)
        draft <- client.createDraft(payload)
      yield
        val draftId  = str(draft.draft_id)
        val bbThread = ctx.threadId.asInstanceOf[js.UndefOr[String]]
        bbThread.foreach { tid =>
          Drafts.record(db, draftId, tid, replyingIn = None)
          publishChanged(bb, tid)
        }
        Right(filedReport(draftId, draftView(draft).hash, bbThread.isDefined))

  def fileReply(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      emailThreadId: String,
      body: String,
      attach: List[String],
      ctx: js.Dynamic
  )(using ExecutionContext): Future[Either[String, String]] =
    Mapping.lookup(db, emailThreadId) match
      case None =>
        Future.successful(Left(s"unknown email thread: $emailThreadId (see `bb agentmail threads`)"))
      case Some(mapping) =>
        val lastMessageId = str(mapping.last_message_id)
        if lastMessageId.isEmpty then Future.successful(Left(s"no message to reply to in thread $emailThreadId"))
        else
          for
            client      <- clientFromSettings(settings)
            hostId      <- invokingHostId(bb, ctx)
            attachments <- readAttachments(bb, hostId, attach)
            payload = draftBase(body, attachments)
            _       = payload.updateDynamic("in_reply_to")(lastMessageId)
            _       = payload.updateDynamic("reply_all")(true)
            draft <- client.createDraft(payload)
          yield
            val draftId  = str(draft.draft_id)
            val bbThread = ctx.threadId.asInstanceOf[js.UndefOr[String]]
            bbThread.foreach { tid =>
              Drafts.record(db, draftId, tid, replyingIn = Some(emailThreadId))
              publishChanged(bb, tid)
            }
            Right(filedReport(draftId, draftView(draft).hash, bbThread.isDefined))

  /** A pending draft as it is now, with its hash. */
  def read(settings: BbSettingsHandle, db: SqliteDb, draftId: String)(using
      ExecutionContext
  ): Future[Either[String, String]] =
    Drafts.pending(db, draftId) match
      case Left(reason) => Future.successful(Left(s"$reason (see `bb agentmail drafts`)"))
      case Right(_) =>
        for
          client <- clientFromSettings(settings)
          draft  <- client.getDraft(draftId)
        yield Right(draftView(draft).describe)

  /** Revises a pending draft in place; `attach` adds files. Refused, with the draft as it is now, unless the draft
    * still has `expectedHash`: the user may have edited it in the Email panel since the agent last saw it.
    */
  def update(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      draftId: String,
      expectedHash: String,
      to: List[String],
      cc: List[String],
      subject: Option[String],
      body: Option[String],
      attach: List[String],
      ctx: js.Dynamic
  )(using ExecutionContext): Future[Either[String, String]] =
    Drafts.pending(db, draftId) match
      case Left(reason) => Future.successful(Left(s"$reason (see `bb agentmail drafts`)"))
      case Right(row) =>
        for
          client  <- clientFromSettings(settings)
          current <- client.getDraft(draftId).map(draftView)
          result <-
            if current.hash != expectedHash then Future.successful(Left(DraftView.changedReport(expectedHash, current)))
            else
              for
                hostId      <- invokingHostId(bb, ctx)
                attachments <- readAttachments(bb, hostId, attach)
                payload = js.Dynamic.literal()
                _       = if to.nonEmpty then payload.updateDynamic("to")(to.toJSArray)
                _       = if cc.nonEmpty then payload.updateDynamic("cc")(cc.toJSArray)
                _       = subject.foreach(s => payload.updateDynamic("subject")(s))
                _       = body.foreach(EmailBody.set(payload, _))
                _       = if attachments.nonEmpty then payload.updateDynamic("add_attachments")(attachments)
                updated <- client.updateDraft(draftId, payload)
              yield
                publishDraftChanged(bb, str(row.bb_thread_id), draftId)
                Right(
                  s"""Draft $draftId updated. Still pending the user's review — NOT SENT.
                     |Hash: ${draftView(updated).hash}""".stripMargin
                )
        yield result

object Cli:
  private def ok(stdout: String): js.Dynamic =
    js.Dynamic.literal("exitCode" -> 0, "stdout" -> stdout)
  private def err(message: String): js.Dynamic =
    js.Dynamic.literal("exitCode" -> 1, "stderr" -> message)

  /** `--flag value` pairs; repeated flags accumulate. Returns flag -> values plus positionals. */
  private def parseArgs(argv: List[String]): (Map[String, List[String]], List[String]) =
    @annotation.tailrec
    def loop(
        rest: List[String],
        flags: Map[String, List[String]],
        positional: List[String]
    ): (Map[String, List[String]], List[String]) =
      rest match
        case flag :: value :: tail if flag.startsWith("--") && !value.startsWith("--") =>
          val name = flag.drop(2)
          loop(tail, flags.updated(name, flags.getOrElse(name, Nil) :+ value), positional)
        case flag :: tail if flag.startsWith("--") =>
          // Bare flag (followed by another flag or nothing) is boolean true.
          val name = flag.drop(2)
          loop(tail, flags.updated(name, flags.getOrElse(name, Nil) :+ "true"), positional)
        case value :: tail => loop(tail, flags, positional :+ value)
        case Nil           => (flags, positional)
    loop(argv, Map.empty, Nil)

  def register(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb): Unit =
    bb.cli.register(
      js.Dynamic.literal(
        "name"    -> "agentmail",
        "summary" -> "Email via AgentMail: file drafts the user reviews and sends; replies come back to the sending thread",
        "commands" -> js.Array(
          js.Dynamic.literal(
            "name"    -> "send",
            "summary" -> "File a new-email draft for the user to review and send (nothing is sent directly)",
            "usage"   -> "bb agentmail send --to a@b.com [--to ...] [--cc ...] --subject S --body MARKDOWN [--attach /abs/path]..."
          ),
          js.Dynamic.literal(
            "name"    -> "reply",
            "summary" -> "File a reply-all draft within an existing email thread",
            "usage"   -> "bb agentmail reply --thread AGENTMAIL_THREAD_ID --body MARKDOWN [--attach /abs/path]..."
          ),
          js.Dynamic.literal(
            "name"    -> "read-draft",
            "summary" -> "Show a pending draft as it is now, with the user's edits, and its hash",
            "usage"   -> "bb agentmail read-draft --draft DRAFT_ID"
          ),
          js.Dynamic.literal(
            "name"    -> "update-draft",
            "summary" -> "Revise a pending draft in place; refused if it no longer has the hash given (the user edited it)",
            "usage"   -> "bb agentmail update-draft --draft DRAFT_ID --hash HASH [--to ...] [--cc ...] [--subject S] [--body MARKDOWN] [--attach /abs/path]..."
          ),
          js.Dynamic.literal(
            "name"    -> "drafts",
            "summary" -> "List pending drafts filed by this bb thread (all with --all)",
            "usage"   -> "bb agentmail drafts [--all]"
          ),
          js.Dynamic.literal(
            "name"    -> "threads",
            "summary" -> "List email threads owned by this bb thread (all with --all)",
            "usage"   -> "bb agentmail threads [--all]"
          ),
          js.Dynamic.literal(
            "name"    -> "read",
            "summary" -> "Show the messages of an email thread",
            "usage"   -> "bb agentmail read --thread AGENTMAIL_THREAD_ID [--full]"
          ),
          js.Dynamic.literal(
            "name"    -> "attachment",
            "summary" -> "Download an attachment from a received email",
            "usage"   -> "bb agentmail attachment --message MESSAGE_ID --attachment ATTACHMENT_ID --out /abs/path"
          ),
          js.Dynamic.literal(
            "name"    -> "unanswered",
            "summary" -> "List every email thread waiting for a reply, longest wait first",
            "usage"   -> "bb agentmail unanswered"
          ),
          js.Dynamic.literal(
            "name"    -> "no-reply-needed",
            "summary" -> "Take an email thread off the unanswered list because its newest message needs no reply",
            "usage"   -> "bb agentmail no-reply-needed --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --reason WHY"
          ),
          js.Dynamic.literal(
            "name"    -> "move",
            "summary" -> "Move an email thread to another bb thread, or to a new thread in a project; its email is delivered there",
            "usage"   -> "bb agentmail move --thread AGENTMAIL_THREAD_ID (--to BB_THREAD_ID | --project PROJECT)"
          ),
          js.Dynamic.literal(
            "name"    -> "clients",
            "summary" -> "List, add or remove client addresses and domains; email from a client that starts a new email thread starts a bb thread in their project",
            "usage"   -> "bb agentmail clients [add ADDRESS_OR_DOMAIN --project PROJECT | remove ADDRESS_OR_DOMAIN]"
          ),
          js.Dynamic.literal(
            "name"    -> "poll",
            "summary" -> "Check for new inbound email now instead of waiting for the schedule",
            "usage"   -> "bb agentmail poll"
          )
        ),
        "run" -> ((argv: js.Array[String], ctx: js.Dynamic) => run(bb, settings, db, argv.toList, ctx).toJSPromise)
      )
    )

  private def run(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      argv: List[String],
      ctx: js.Dynamic
  ): Future[js.Dynamic] =
    val result = argv match
      case "send" :: rest         => send(bb, settings, db, rest, ctx)
      case "reply" :: rest        => reply(bb, settings, db, rest, ctx)
      case "update-draft" :: rest => updateDraft(bb, settings, db, rest, ctx)
      case "read-draft" :: rest   => readDraft(settings, db, rest)
      case "drafts" :: rest       => Future.successful(drafts(db, rest, ctx))
      case "poll" :: _            => Poller.poll(bb, settings, db).map(_ => ok("poll completed (see bb plugin logs agentmail)"))
      case "threads" :: rest      => Future.successful(threads(db, rest, ctx))
      case "read" :: rest         => read(settings, rest)
      case "attachment" :: rest   => attachment(bb, settings, rest, ctx)
      case "unanswered" :: _      => Future.successful(unanswered(db))
      case "no-reply-needed" :: rest => Future.successful(noReplyNeeded(bb, db, rest))
      case "move" :: rest         => move(bb, settings, db, rest)
      case "clients" :: rest      => clients(bb, db, rest)
      case other =>
        Future.successful(
          err(
            s"unknown command: ${other.mkString(" ")}\nCommands: send, reply, read-draft, update-draft, drafts, threads, read, attachment, unanswered, no-reply-needed, move, clients, poll"
          )
        )
    result.recover { case e => err(e.getMessage) }

  private def send(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      argv: List[String],
      ctx: js.Dynamic
  ): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    val to         = flags.getOrElse("to", Nil)
    if to.isEmpty then Future.successful(err("--to is required"))
    else if !flags.contains("body") then Future.successful(err("--body is required"))
    else
      Outbound
        .fileSend(
          bb,
          settings,
          db,
          to = to,
          cc = flags.getOrElse("cc", Nil),
          subject = flags.getOrElse("subject", Nil).mkString(" "),
          body = flags.getOrElse("body", Nil).mkString("\n"),
          attach = flags.getOrElse("attach", Nil),
          ctx = ctx
        )
        .map(_.fold(err, ok))

  private def reply(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      argv: List[String],
      ctx: js.Dynamic
  ): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    (flags.get("thread").flatMap(_.headOption), flags.contains("body")) match
      case (None, _)  => Future.successful(err("--thread is required (see `bb agentmail threads`)"))
      case (_, false) => Future.successful(err("--body is required"))
      case (Some(threadId), _) =>
        Outbound
          .fileReply(
            bb,
            settings,
            db,
            threadId,
            body = flags.getOrElse("body", Nil).mkString("\n"),
            attach = flags.getOrElse("attach", Nil),
            ctx = ctx
          )
          .map(_.fold(err, ok))

  private def updateDraft(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      argv: List[String],
      ctx: js.Dynamic
  ): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    (flags.get("draft").flatMap(_.headOption), flags.get("hash").flatMap(_.headOption)) match
      case (None, _) => Future.successful(err("--draft is required (see `bb agentmail drafts`)"))
      case (Some(draftId), None) =>
        Future.successful(err(s"--hash is required: the hash of the draft as you last saw it (see `bb agentmail read-draft --draft $draftId`)"))
      case (Some(draftId), Some(hash)) =>
        Outbound
          .update(
            bb,
            settings,
            db,
            draftId,
            expectedHash = hash,
            to = flags.getOrElse("to", Nil),
            cc = flags.getOrElse("cc", Nil),
            subject = flags.get("subject").map(_.mkString(" ")),
            body = flags.get("body").map(_.mkString("\n")),
            attach = flags.getOrElse("attach", Nil),
            ctx = ctx
          )
          .map(_.fold(err, ok))

  private def readDraft(settings: BbSettingsHandle, db: SqliteDb, argv: List[String]): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    flags.get("draft").flatMap(_.headOption) match
      case None          => Future.successful(err("--draft is required (see `bb agentmail drafts`)"))
      case Some(draftId) => Outbound.read(settings, db, draftId).map(_.fold(err, ok))

  private def drafts(db: SqliteDb, argv: List[String], ctx: js.Dynamic): js.Dynamic =
    val (flags, _) = parseArgs(argv)
    val all        = flags.get("all").exists(_.lastOption.exists(_ != "false"))
    val bbThread   = ctx.threadId.asInstanceOf[js.UndefOr[String]]
    val rows =
      if all || bbThread.isEmpty then Drafts.allPending(db)
      else Drafts.pendingFor(db, bbThread.get)
    if rows.isEmpty then ok("No pending drafts.")
    else
      val lines = rows.map(row => s"${str(row.draft_id)}  bbThread=${str(row.bb_thread_id)}")
      ok(lines.mkString("\n"))

  private def threads(db: SqliteDb, argv: List[String], ctx: js.Dynamic): js.Dynamic =
    val (flags, _) = parseArgs(argv)
    val all        = flags.get("all").exists(_.lastOption.exists(_ != "false"))
    val bbThread   = ctx.threadId.asInstanceOf[js.UndefOr[String]]
    val rows =
      if all || bbThread.isEmpty then db.prepare("SELECT * FROM email_threads ORDER BY created_at DESC").all()
      else
        db.prepare("SELECT * FROM email_threads WHERE bb_thread_id = ? ORDER BY created_at DESC")
          .all(bbThread.get)
    if rows.isEmpty then ok("No email threads.")
    else
      val lines = rows.map { row =>
        s"${str(row.agentmail_thread_id)}  subject=${str(row.subject)}  with=${str(row.counterparty)}  bbThread=${str(row.bb_thread_id)}"
      }
      ok(lines.mkString("\n"))

  private def unanswered(db: SqliteDb): js.Dynamic =
    val lines = Unanswered.waiting(db).map { row =>
      val threadId = str(row.agentmail_thread_id)
      val since    = new js.Date(str(row.waiting_since).toDouble * 1000).toISOString()
      val owner    = Mapping.lookup(db, threadId).fold("(not delivered yet)")(m => str(m.bb_thread_id))
      val drafted  = if Drafts.pendingReplies(db, threadId).isEmpty then "" else "  (reply drafted, not sent)"
      s"$threadId  waitingSince=$since  from=${str(row.sender)}  subject=${str(row.subject)}  message=${str(row.message_id)}  bbThread=$owner$drafted"
    }
    ok(if lines.isEmpty then "No email is waiting for a reply." else lines.mkString("\n"))

  private def noReplyNeeded(bb: BbApi, db: SqliteDb, argv: List[String]): js.Dynamic =
    val (flags, _) = parseArgs(argv)
    (
      flags.get("thread").flatMap(_.headOption),
      flags.get("message").flatMap(_.headOption),
      flags.get("reason").flatMap(_.headOption)
    ) match
      case (Some(thread), Some(message), Some(reason)) =>
        Unanswered.dismiss(bb, db, thread, message, by = "agent", Some(reason)).fold(err, ok)
      case _ => err("--thread, --message, and --reason are all required (see `bb agentmail unanswered`)")

  private def read(settings: BbSettingsHandle, argv: List[String]): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    flags.get("thread").flatMap(_.headOption) match
      case None => Future.successful(err("--thread is required"))
      case Some(threadId) =>
        clientFromSettings(settings).flatMap { client =>
          client.getThread(threadId).map { thread =>
            val messages = thread.messages.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
            messages.fold(ok(js.JSON.stringify(thread.asInstanceOf[js.Object], null, 2))) { msgs =>
              val full = flags.contains("full")
              val shortened = msgs.exists(m => newText(m)._2)
              val rendered = msgs.map { m =>
                val attachments = m.attachments
                  .asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
                  .map { list =>
                    if list.isEmpty then ""
                    else
                      list
                        .map(a => s"  [attachment] ${str(a.filename)} (id: ${str(a.attachment_id)})")
                        .mkString("\n", "\n", "")
                  }
                  .getOrElse("")
                val text = if full then wholeText(m) else newText(m)._1
                val body        = if text.nonEmpty then text else "(no text)"
                val warningLine = authenticationWarning(m).fold("")(w => s"$w\n")
                s"--- ${str(m.timestamp)}  from ${str(m.selectDynamic("from"))}  (message ${str(m.message_id)})\n$warningLine$body$attachments"
              }
              val note =
                if full || !shortened then ""
                else "\n\n(Messages show only their new text, without the quoted history. --full shows them whole.)"
              ok(rendered.mkString("\n\n") + note)
            }
          }
        }

  private def move(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb, argv: List[String]): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    val moved = (
      flags.get("thread").flatMap(_.headOption),
      flags.get("to").flatMap(_.headOption),
      flags.get("project").flatMap(_.headOption)
    ) match
      case (None, _, _)                        => Future.successful(Left("--thread is required (see `bb agentmail threads --all`)"))
      case (Some(thread), Some(to), None)      => Poller.moveToThread(bb, settings, db, thread, to)
      case (Some(thread), None, Some(project)) => Poller.moveToProject(bb, settings, db, thread, project)
      case _ => Future.successful(Left("give exactly one of --to BB_THREAD_ID and --project PROJECT"))
    moved.map(_.fold(err, ok))

  private def clients(bb: BbApi, db: SqliteDb, argv: List[String]): Future[js.Dynamic] =
    val (flags, positional) = parseArgs(argv)
    positional match
      case Nil => Clients.describe(bb, db).map(ok)
      case List("add", entry) =>
        flags.get("project").flatMap(_.headOption) match
          case None          => Future.successful(err("--project is required (see `bb project list`)"))
          case Some(project) => Clients.add(bb, db, entry, project).map(_.fold(err, ok))
      case List("remove", entry) => Future.successful(Clients.remove(db, entry).fold(err, ok))
      case _ =>
        Future.successful(err("usage: bb agentmail clients [add ADDRESS_OR_DOMAIN --project PROJECT | remove ADDRESS_OR_DOMAIN]"))

  private def attachment(
      bb: BbApi,
      settings: BbSettingsHandle,
      argv: List[String],
      ctx: js.Dynamic
  ): Future[js.Dynamic] =
    val (flags, _) = parseArgs(argv)
    (
      flags.get("message").flatMap(_.headOption),
      flags.get("attachment").flatMap(_.headOption),
      flags.get("out").flatMap(_.headOption)
    ) match
      case (Some(messageId), Some(attachmentId), Some(out)) =>
        for
          client          <- clientFromSettings(settings)
          hostId          <- invokingHostId(bb, ctx)
          (meta, base64)  <- client.downloadAttachment(messageId, attachmentId)
          writeArgs = js.Dynamic.literal(
            "path"            -> out,
            "content"         -> base64,
            "contentEncoding" -> "base64",
            "createParents"   -> true
          )
          _ = hostId.foreach(h => writeArgs.updateDynamic("hostId")(h))
          written <- bb.sdk.files.write(writeArgs).toFuture
        yield ok(s"Wrote ${str(written.sizeBytes)} bytes to $out (${str(meta.filename)})")
      case _ => Future.successful(err("--message, --attachment, and --out are all required"))

/** Native agent tools. None of them can send email: the email tools only file
  * or revise drafts, and sending is exclusively the user's Send button in the
  * Email panel (the sendDraft rpc). The others are about inbound email: marking
  * an email thread as needing no reply, moving one to another bb thread, and
  * the user's list of clients.
  */
object Tools:
  private val AttachmentsDescription =
    "Absolute paths of files to attach, on the machine this thread's environment runs on"

  private val BodyDescription =
    "Markdown: recipients see it formatted (headings, bold, lists, links, tables), or as written if their " +
      "email client shows plain text. Every line break is kept, so don't wrap lines. HTML is not supported."

  private def textError(message: String): js.Any =
    js.Dynamic.literal(
      "content" -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> message)),
      "isError" -> true
    )

  private def optionalStr(value: js.Dynamic): Option[String] =
    Some(str(value)).filter(_.nonEmpty)

  private def stringSchema(description: String): js.Dynamic =
    js.Dynamic.literal("type" -> "string", "description" -> description)

  private def stringArraySchema(description: String): js.Dynamic =
    js.Dynamic.literal(
      "type"        -> "array",
      "items"       -> js.Dynamic.literal("type" -> "string"),
      "description" -> description
    )

  def register(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb): Unit =
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_send",
        "description" ->
          ("File a new-email draft via AgentMail for the user to review. This does NOT send anything: " +
            "the draft appears in this thread's Email panel, where only the user can send (or discard) it. " +
            "Returns the draft id and its hash; read the draft as it is now with agentmail_read_draft, and revise " +
            "it with agentmail_update_draft. If the user sends it, a " +
            "message is delivered into this thread, and replies to the email arrive here too."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Filing email draft",
            "completed" -> "Filed email draft"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "to"          -> stringArraySchema("Recipient email addresses"),
            "cc"          -> stringArraySchema("Cc email addresses"),
            "subject"     -> stringSchema("Subject line"),
            "body"        -> stringSchema(BodyDescription),
            "attachments" -> stringArraySchema(AttachmentsDescription)
          ),
          "required"             -> js.Array("to", "body"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, toolCtx: js.Dynamic) =>
          executeSend(bb, settings, db, input, toolCtx).toJSPromise
        )
      )
    )
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_reply",
        "description" ->
          ("File a reply-all draft within an existing AgentMail email thread owned by this bb thread: " +
            "it replies to the thread's latest message, addressed to that message's sender and all its " +
            "To and Cc recipients except this inbox. To narrow the recipients, replace to/cc with " +
            "agentmail_update_draft. Returns the draft id and its hash. Like agentmail_send, this does NOT send " +
            "anything — the user reviews and sends the draft from the Email panel."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Filing email reply draft",
            "completed" -> "Filed email reply draft"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "thread"      -> stringSchema("AgentMail thread id (from `bb agentmail threads` or a delivered reply)"),
            "body"        -> stringSchema(BodyDescription),
            "attachments" -> stringArraySchema(AttachmentsDescription)
          ),
          "required"             -> js.Array("thread", "body"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, toolCtx: js.Dynamic) =>
          executeReply(bb, settings, db, input, toolCtx).toJSPromise
        )
      )
    )
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_read_draft",
        "description" ->
          ("Read a pending email draft as it is now: its recipients, subject, attachments, body and hash. " +
            "The user may have edited it in the Email panel since it was filed; read it before revising it " +
            "with agentmail_update_draft, which takes the hash."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Reading email draft",
            "completed" -> "Read email draft"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "draft" -> stringSchema("Draft id returned by agentmail_send / agentmail_reply")
          ),
          "required"             -> js.Array("draft"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, _: js.Dynamic) =>
          optionalStr(input.draft)
            .fold(Future.successful(Left("draft is required")))(Outbound.read(settings, db, _))
            .map(_.fold(textError, message => message: js.Any))
            .recover { case e => textError(e.getMessage) }
            .toJSPromise
        )
      )
    )
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_update_draft",
        "description" ->
          ("Revise a pending email draft in place (e.g. after the user asks for changes). Only the " +
            "supplied fields change; attachments are added, not replaced. Give the hash of the version you " +
            "revised: if the draft no longer has it (the user edited it in the Email panel), nothing changes " +
            "and the result gives the draft as it is now and its hash, to redo the change on top of the user's " +
            "edits. Returns the new hash. The draft stays pending until the user sends it from the Email panel."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Updating email draft",
            "completed" -> "Updated email draft"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "draft" -> stringSchema("Draft id returned by agentmail_send / agentmail_reply"),
            "hash" -> stringSchema(
              "Hash of the draft as you last saw it, from agentmail_send, agentmail_reply, agentmail_read_draft " +
                "or a previous agentmail_update_draft"
            ),
            "to"          -> stringArraySchema("Replacement recipient addresses"),
            "cc"          -> stringArraySchema("Replacement Cc addresses"),
            "subject"     -> stringSchema("Replacement subject line"),
            "body"        -> stringSchema("Replacement body. " + BodyDescription),
            "attachments" -> stringArraySchema(AttachmentsDescription + " (added to the draft)")
          ),
          "required"             -> js.Array("draft", "hash"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, toolCtx: js.Dynamic) =>
          executeUpdate(bb, settings, db, input, toolCtx).toJSPromise
        )
      )
    )
    registerRouting(bb, settings, db)

  private def registerRouting(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb): Unit =
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_no_reply_needed",
        "description" ->
          ("Take an email thread off the user's list of unanswered email, because its newest message needs no " +
            "reply: a thank-you that ends the conversation, an automatic notice, a message meant for someone else " +
            "on it. Not when it asks, requests or reports anything, or when unsure: a client left waiting is " +
            "worse than a reply too many. The user sees the reason and can put it back; a new message puts it " +
            "back too. Sending a reply takes it off the list by itself."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Marking email as needing no reply",
            "completed" -> "Marked email as needing no reply"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "thread"  -> stringSchema("AgentMail thread id (from the delivered email or `bb agentmail unanswered`)"),
            "message" -> stringSchema("Id of the newest message you read in it; refused if a newer one came in"),
            "reason"  -> stringSchema("Why it needs no reply, in a few words, for the user")
          ),
          "required"             -> js.Array("thread", "message", "reason"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, _: js.Dynamic) =>
          val result = (optionalStr(input.thread), optionalStr(input.message), optionalStr(input.reason)) match
            case (Some(thread), Some(message), Some(reason)) =>
              Unanswered.dismiss(bb, db, thread, message, by = "agent", Some(reason))
            case _ => Left("thread, message and reason are all required")
          Future.successful(result.fold(textError, message => message: js.Any)).toJSPromise
        )
      )
    )
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_move",
        "description" ->
          ("Move an email thread to the bb thread it belongs with: an existing bb thread (`to`), or a new " +
            "thread in a project (`project`). The email received on it so far is delivered there, and later " +
            "messages in the email thread go there instead of to the bb thread that had it."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Moving email thread",
            "completed" -> "Moved email thread"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "thread"  -> stringSchema("AgentMail thread id (from a delivered email or `bb agentmail threads --all`)"),
            "to"      -> stringSchema("Id of the existing bb thread to move it to; give this or project"),
            "project" -> stringSchema("Id or name of the project to start a new thread in; give this or to")
          ),
          "required"             -> js.Array("thread"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, _: js.Dynamic) =>
          val moved = (optionalStr(input.thread), optionalStr(input.to), optionalStr(input.project)) match
            case (None, _, _)                        => Future.successful(Left("thread is required"))
            case (Some(thread), Some(to), None)      => Poller.moveToThread(bb, settings, db, thread, to)
            case (Some(thread), None, Some(project)) => Poller.moveToProject(bb, settings, db, thread, project)
            case _                                   => Future.successful(Left("give exactly one of to and project"))
          moved
            .map(_.fold(textError, message => message: js.Any))
            .recover { case e => textError(e.getMessage) }
            .toJSPromise
        )
      )
    )
    bb.agents.registerTool(
      js.Dynamic.literal(
        "name" -> "agentmail_clients",
        "description" ->
          ("The user's clients: email addresses and domains, each listed as a client of one project. Email " +
            "from a client that starts a new conversation starts a thread in their project. `list` shows them; " +
            "`add` lists an address or domain for a project, replacing any project it had; `remove` stops " +
            "listing one. Add or remove only when the user asks or agrees."),
        "presentation" -> js.Dynamic.literal(
          "label" -> js.Dynamic.literal(
            "pending"   -> "Updating email clients",
            "completed" -> "Email clients"
          )
        ),
        "parameters" -> js.Dynamic.literal(
          "type" -> "object",
          "properties" -> js.Dynamic.literal(
            "action" -> js.Dynamic.literal(
              "type"        -> "string",
              "enum"        -> js.Array("list", "add", "remove"),
              "description" -> "What to do"
            ),
            "client"  -> stringSchema("Email address or domain (e.g. clientco.example), for add and remove"),
            "project" -> stringSchema("Id or name of the client's project, for add")
          ),
          "required"             -> js.Array("action"),
          "additionalProperties" -> false
        ),
        "execute" -> ((input: js.Dynamic, _: js.Dynamic) =>
          val request = (str(input.action), optionalStr(input.client), optionalStr(input.project))
          val result: Future[Either[String, String]] = request match
            case ("list", _, _)                       => Clients.describe(bb, db).map(Right(_))
            case ("add", Some(client), Some(project)) => Clients.add(bb, db, client, project)
            case ("add", _, _)                        => Future.successful(Left("add needs client and project"))
            case ("remove", Some(client), _)          => Future.successful(Clients.remove(db, client))
            case ("remove", None, _)                  => Future.successful(Left("remove needs client"))
            case (other, _, _)                        => Future.successful(Left(s"unknown action: $other"))
          result
            .map(_.fold(textError, message => message: js.Any))
            .recover { case e => textError(e.getMessage) }
            .toJSPromise
        )
      )
    )

  private def executeSend(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      input: js.Dynamic,
      toolCtx: js.Dynamic
  ): Future[js.Any] =
    val to   = strArray(input.to)
    val body = str(input.body)
    if to.isEmpty then Future.successful(textError("to must contain at least one recipient address"))
    else if body.isEmpty then Future.successful(textError("body is required"))
    else
      Outbound
        .fileSend(
          bb,
          settings,
          db,
          to = to,
          cc = strArray(input.cc),
          subject = str(input.subject),
          body = body,
          attach = strArray(input.attachments),
          ctx = toolCtx
        )
        .map(_.fold(textError, message => message: js.Any))
        .recover { case e => textError(e.getMessage) }

  private def executeReply(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      input: js.Dynamic,
      toolCtx: js.Dynamic
  ): Future[js.Any] =
    val emailThreadId = str(input.thread)
    val body          = str(input.body)
    if emailThreadId.isEmpty then Future.successful(textError("thread is required"))
    else if body.isEmpty then Future.successful(textError("body is required"))
    else
      Outbound
        .fileReply(
          bb,
          settings,
          db,
          emailThreadId,
          body = body,
          attach = strArray(input.attachments),
          ctx = toolCtx
        )
        .map(_.fold(textError, message => message: js.Any))
        .recover { case e => textError(e.getMessage) }

  private def executeUpdate(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      input: js.Dynamic,
      toolCtx: js.Dynamic
  ): Future[js.Any] =
    val draftId = str(input.draft)
    val hash    = str(input.hash)
    if draftId.isEmpty then Future.successful(textError("draft is required"))
    else if hash.isEmpty then
      Future.successful(textError(s"hash is required: the hash of the draft as you last saw it (see agentmail_read_draft)"))
    else
      Outbound
        .update(
          bb,
          settings,
          db,
          draftId,
          expectedHash = hash,
          to = strArray(input.to),
          cc = strArray(input.cc),
          subject = optionalStr(input.subject),
          body = optionalStr(input.body),
          attach = strArray(input.attachments),
          ctx = toolCtx
        )
        .map(_.fold(textError, message => message: js.Any))
        .recover { case e => textError(e.getMessage) }

/** The frontend data plane: the Email panel, the Email page and its navigation
  * badge, the thread-header badge, and the user-only send/discard/edit
  * operations.
  */
object Rpc:
  /** Minimal Standard Schema v1 value: bb's RPC layer only needs `~standard.validate`. */
  private def make(validate: js.Function1[js.Any, js.Any]): js.Any =
    js.Dynamic.literal(
      "~standard" -> js.Dynamic.literal("version" -> 1, "vendor" -> "bb-plugin-agentmail", "validate" -> validate)
    )

  private def invalid(message: String): js.Any =
    js.Dynamic.literal("issues" -> js.Array(js.Dynamic.literal("message" -> message)))

  private val passthrough: js.Any =
    make(js.Any.fromFunction1(value => js.Dynamic.literal("value" -> value.asInstanceOf[js.Any])))

  /** An object with exactly these required non-empty string fields (extra fields pass through). */
  private def strings(fields: String*): js.Any =
    make(js.Any.fromFunction1 { value =>
      if value == null || js.typeOf(value) != "object" then invalid("expected an object")
      else
        val d = value.asInstanceOf[js.Dynamic]
        fields
          .collectFirst {
            case name
                if {
                  val v = d.selectDynamic(name)
                  js.typeOf(v) != "string" || v.asInstanceOf[String].isEmpty
                } =>
              invalid(s"$name must be a non-empty string")
          }
          .getOrElse(js.Dynamic.literal("value" -> value.asInstanceOf[js.Any]))
    })

  private def method(input: js.Any): js.Any =
    js.Dynamic.literal("input" -> input, "output" -> passthrough)

  private def draftSummary(d: js.Dynamic): js.Dynamic =
    val attachments = d.attachments
      .asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
      .fold(js.Array[String]())(_.map(a => str(a.filename)))
    val text = str(d.text)
    val html = str(d.html)
    js.Dynamic.literal(
      "draftId"       -> str(d.draft_id),
      "to"            -> strArray(d.to).toJSArray,
      "cc"            -> strArray(d.cc).toJSArray,
      "subject"       -> str(d.subject),
      "text"          -> text,
      "html"          -> html,
      "hasCustomHtml" -> (html.nonEmpty && html != EmailBody.html(text)),
      "inReplyTo"     -> str(d.in_reply_to),
      "updatedAt"     -> str(d.updated_at),
      "attachments"   -> attachments
    )

  private val PreviewLength = 200

  /** What a draft card shows of an AgentMail draft: the start of its text with
    * whitespace collapsed, not the whole body.
    */
  def cardSummary(d: js.Dynamic): js.Dynamic =
    js.Dynamic.literal(
      "to"              -> strArray(d.to).toJSArray,
      "cc"              -> strArray(d.cc).toJSArray,
      "subject"         -> str(d.subject),
      "preview"         -> str(d.text).split("\\s+").filter(_.nonEmpty).mkString(" ").take(PreviewLength),
      "isReply"         -> str(d.in_reply_to).nonEmpty,
      "attachmentCount" -> d.attachments.asInstanceOf[js.UndefOr[js.Array[js.Any]]].fold(0)(_.length)
    )

  def register(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb): Unit =
    bb.rpc.register(
      js.Dynamic.literal(
        "emailBadge"     -> method(strings("threadId")),
        "emailState"     -> method(strings("threadId")),
        "draftCard"      -> method(strings("draftId")),
        "threadMessages" -> method(strings("emailThreadId")),
        "replyContext"   -> method(strings("messageId")),
        "saveDraft"      -> method(strings("draftId")),
        "sendDraft"      -> method(strings("draftId")),
        "discardDraft"   -> method(strings("draftId")),
        "unanswered"     -> method(passthrough),
        "emailThread"    -> method(strings("emailThreadId")),
        "noReplyNeeded"  -> method(strings("emailThreadId", "messageId")),
        "needsReply"     -> method(strings("emailThreadId"))
      ),
      js.Dynamic.literal(
        "emailBadge" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          val tid = str(input.threadId)
          js.Dynamic.literal(
            "pendingDrafts" -> Drafts.pendingFor(db, tid).size,
            "emailThreads"  -> db
              .prepare("SELECT COUNT(*) AS n FROM email_threads WHERE bb_thread_id = ?")
              .get(tid)
              .fold(0)(row => str(row.n).toIntOption.getOrElse(0))
          )
        },
        "emailState" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          emailState(bb, settings, db, str(input.threadId)).toJSPromise
        },
        "draftCard" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          draftCard(bb, settings, db, str(input.draftId)).toJSPromise
        },
        "threadMessages" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          threadMessages(settings, str(input.emailThreadId)).toJSPromise
        },
        "replyContext" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          replyContext(settings, str(input.messageId)).toJSPromise
        },
        "saveDraft" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          saveDraft(bb, settings, db, input).toJSPromise
        },
        "sendDraft" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          sendDraft(bb, settings, db, str(input.draftId)).toJSPromise
        },
        "discardDraft" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          discardDraft(bb, settings, db, str(input.draftId)).toJSPromise
        },
        "unanswered" -> js.Any.fromFunction1 { (_: js.Dynamic) => unanswered(db) },
        "emailThread" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          emailThread(bb, settings, db, str(input.emailThreadId)).toJSPromise
        },
        "noReplyNeeded" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          Unanswered
            .dismiss(bb, db, str(input.emailThreadId), str(input.messageId), by = "user", reason = None)
            .fold(rejected, _ => Future.successful(js.Dynamic.literal("ok" -> true)))
            .toJSPromise
        },
        "needsReply" -> js.Any.fromFunction1 { (input: js.Dynamic) =>
          Unanswered.reopen(bb, db, str(input.emailThreadId))
          js.Dynamic.literal("ok" -> true)
        }
      )
    )

  /** The Email page's lists: the email threads `waiting` for a reply, longest first; those `dismissed` as needing
    * none, latest first; and `otherDrafts`, the pending drafts that reply to none of the waiting ones.
    */
  private def unanswered(db: SqliteDb): js.Dynamic =
    def item(row: js.Dynamic): js.Dynamic =
      js.Dynamic.literal(
        "emailThreadId"   -> row.agentmail_thread_id,
        "messageId"       -> row.message_id,
        "sender"          -> row.sender,
        "subject"         -> row.subject,
        "snippet"         -> row.snippet,
        "waitingSince"    -> row.waiting_since,
        "urgent"          -> Unanswered.isUrgent(row),
        "hasDraft"        -> Drafts.pendingReplies(db, str(row.agentmail_thread_id)).nonEmpty,
        "dismissedBy"     -> row.dismissed_by,
        "dismissedReason" -> row.dismissed_reason
      )
    val waiting   = Unanswered.waiting(db)
    val waitingId = waiting.map(row => str(row.agentmail_thread_id)).toSet
    js.Dynamic.literal(
      "waiting"   -> waiting.map(item).toJSArray,
      "dismissed" -> Unanswered.dismissed(db).map(item).toJSArray,
      "otherDrafts" -> Drafts
        .allPending(db)
        .filterNot(row => waitingId(str(row.email_thread_id)))
        .map(row => str(row.draft_id))
        .toJSArray
    )

  /** One email thread for the Email page: its `conversation`, the pending `drafts` that reply in it, and the bb thread
    * that owns it, null while none does.
    */
  private def emailThread(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      emailThreadId: String
  ): Future[js.Dynamic] =
    for
      messages <- threadMessages(settings, emailThreadId)
      client   <- clientFromSettings(settings)
      drafts   <- draftSummaries(bb, db, client, Drafts.pendingReplies(db, emailThreadId))
    yield js.Dynamic.literal(
      "conversation"  -> messages,
      "drafts"        -> drafts,
      "ownerThreadId" -> Mapping.lookup(db, emailThreadId).map(row => str(row.bb_thread_id)).orNull
    )

  /** What the panel shows of each of the drafts `rows` names. */
  private def draftSummaries(
      bb: BbApi,
      db: SqliteDb,
      client: AgentMailClient,
      rows: List[js.Dynamic]
  ): Future[js.Array[js.Any]] =
    rows.foldLeft(Future.successful(js.Array[js.Any]())) { (acc, row) =>
      acc.flatMap { collected =>
        val draftId = str(row.draft_id)
        client
          .getDraft(draftId)
          .map { d =>
            val _ = collected.push(draftSummary(d))
            collected
          }
          .recover { case e =>
            // A draft deleted outside bb (e.g. AgentMail console) self-heals here.
            bb.log.warn(s"dropping stale draft $draftId: ${e.getMessage}")
            Drafts.remove(db, draftId)
            collected
          }
      }
    }

  private def emailState(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      bbThreadId: String
  ): Future[js.Dynamic] =
    clientFromSettings(settings).flatMap { client =>
      draftSummaries(bb, db, client, Drafts.pendingFor(db, bbThreadId))
        .map { drafts =>
          val threads = db
            .prepare("SELECT * FROM email_threads WHERE bb_thread_id = ? ORDER BY created_at DESC")
            .all(bbThreadId)
            .map(row =>
              js.Dynamic.literal(
                "emailThreadId" -> str(row.agentmail_thread_id),
                "subject"       -> str(row.subject),
                "counterparty"  -> str(row.counterparty)
              ): js.Any
            )
          js.Dynamic.literal("drafts" -> drafts, "threads" -> threads)
        }
    }

  /** What a `::agentmail{draft}` card in chat shows: `status` "unknown" for a
    * draft bb has no record of; otherwise the owning bb thread (`ownerThreadId`,
    * `ownerTitle`, null when untitled or unreadable) and `status` "pending"
    * (with the draft's current `summary`), "sent" (with the `summary` as sent
    * and `settledAt`, unix seconds) or "discarded" (with `settledAt`).
    */
  private def draftCard(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb, draftId: String): Future[js.Dynamic] =
    Drafts.find(db, draftId) match
      case None => Future.successful(js.Dynamic.literal("status" -> "unknown"))
      case Some(row) =>
        val owner = str(row.bb_thread_id)
        val ownerTitle = bb.sdk.threads
          .get(js.Dynamic.literal("threadId" -> owner))
          .toFuture
          .map(thread => thread.title.asInstanceOf[js.UndefOr[String | Null]].getOrElse(null))
          .recover { case e =>
            bb.log.warn(s"draft card: cannot read thread $owner: ${e.getMessage}")
            null
          }
        def card(status: String, title: String | Null): js.Dynamic =
          js.Dynamic.literal("status" -> status, "ownerThreadId" -> owner, "ownerTitle" -> title.asInstanceOf[js.Any])
        str(row.outcome) match
          case "" =>
            for
              title  <- ownerTitle
              client <- clientFromSettings(settings)
              d      <- client.getDraft(draftId)
            yield
              val result = card("pending", title)
              result.updateDynamic("summary")(cardSummary(d))
              result
          case outcome =>
            ownerTitle.map { title =>
              val result = card(outcome, title)
              result.updateDynamic("settledAt")(row.settled_at)
              if outcome == "sent" then result.updateDynamic("summary")(js.JSON.parse(str(row.sent_summary)))
              result
            }

  /** What the Email panel shows of a message: `text` and `html` whole, `newText` and `newHtml` without the quoted
    * history AgentMail found (the whole body when it found none), its addresses, whether this inbox sent it, and
    * `authenticationWarning`, the warning for a message labeled unauthenticated, else null.
    */
  private def messageView(m: js.Dynamic, inbox: String): js.Dynamic =
    val from = str(m.selectDynamic("from"))
    val text = wholeText(m)
    val html = str(m.html)
    val attachments = m.attachments
      .asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
      .fold(js.Array[js.Any]())(_.map(a =>
        js.Dynamic.literal(
          "filename"     -> str(a.filename),
          "attachmentId" -> str(a.attachment_id)
        ): js.Any
      ))
    js.Dynamic.literal(
      "messageId"   -> str(m.message_id),
      "from"        -> from,
      "to"          -> strArray(m.to).toJSArray,
      "cc"          -> strArray(m.cc).toJSArray,
      "timestamp"   -> str(m.timestamp),
      "text"        -> text,
      "html"        -> html,
      "newText"     -> newText(m)._1,
      "newHtml"     -> Seq(str(m.extracted_html), html).find(_.nonEmpty).getOrElse(""),
      "direction"   -> (if inbox.nonEmpty && from.contains(inbox) then "sent" else "received"),
      "attachments" -> attachments,
      "authenticationWarning" -> authenticationWarning(m).orNull
    )

  /** An email thread's messages for the panel, oldest first; `participants`, every address on them, other than this
    * inbox, once each; and `ownAddress`, this inbox's address.
    */
  private def conversation(client: AgentMailClient, inbox: String, emailThreadId: String): Future[js.Dynamic] =
    client.getThread(emailThreadId).map { thread =>
      val messages = thread.messages.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].fold(List.empty[js.Dynamic])(_.toList)
      val addresses = messages.flatMap(m => str(m.selectDynamic("from")) :: strArray(m.to) ++ strArray(m.cc))
      js.Dynamic.literal(
        "emailThreadId" -> emailThreadId,
        "messages"      -> messages.map(messageView(_, inbox)).toJSArray,
        "participants"  -> EmailAddress.distinct(addresses, EmailAddress.bare(inbox).toSet).toJSArray,
        "ownAddress"    -> EmailAddress.bare(inbox).getOrElse("")
      )
    }

  private def threadMessages(settings: BbSettingsHandle, emailThreadId: String): Future[js.Dynamic] =
    for
      s      <- settings.get().toFuture
      client <- clientFromSettings(settings)
      result <- conversation(client, str(s.inbox), emailThreadId)
    yield result

  /** The conversation of the message a reply draft answers, which may be in an email thread another bb thread owns. */
  private def replyContext(settings: BbSettingsHandle, messageId: String): Future[js.Dynamic] =
    for
      s       <- settings.get().toFuture
      client  <- clientFromSettings(settings)
      message <- client.getMessage(messageId)
      result  <- conversation(client, str(s.inbox), str(message.thread_id))
    yield result

  private def rejected(message: String): Future[js.Dynamic] =
    Future.failed(new js.JavaScriptException(new js.Error(message)))

  private def saveDraft(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      input: js.Dynamic
  ): Future[js.Dynamic] =
    val draftId = str(input.draftId)
    Drafts.pending(db, draftId) match
      case Left(reason) => rejected(reason)
      case Right(row) =>
        clientFromSettings(settings).flatMap { client =>
          val payload = js.Dynamic.literal()
          input.to.asInstanceOf[js.UndefOr[js.Array[String]]].foreach(v => payload.updateDynamic("to")(v))
          input.cc.asInstanceOf[js.UndefOr[js.Array[String]]].foreach(v => payload.updateDynamic("cc")(v))
          input.subject.asInstanceOf[js.UndefOr[String]].foreach(v => payload.updateDynamic("subject")(v))
          input.text.asInstanceOf[js.UndefOr[String]].foreach(EmailBody.set(payload, _))
          client.updateDraft(draftId, payload).map { d =>
            publishDraftChanged(bb, str(row.bb_thread_id), draftId)
            draftSummary(d)
          }
        }

  private def sendDraft(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      draftId: String
  ): Future[js.Dynamic] =
    Drafts.pending(db, draftId) match
      case Left(reason) => rejected(reason)
      case Right(row) =>
        val bbThreadId = str(row.bb_thread_id)
        clientFromSettings(settings).flatMap { client =>
          for
            draft <- client.getDraft(draftId)
            sent  <- client.sendDraft(draftId)
          yield
            val emailThreadId  = str(sent.thread_id)
            val messageId      = str(sent.message_id)
            val to             = strArray(draft.to)
            val subject        = str(draft.subject)
            val correspondents = (to ++ strArray(draft.cc)).flatMap(EmailAddress.bare).distinct
            Mapping.record(db, emailThreadId, bbThreadId, messageId, subject, to.headOption.getOrElse(""), correspondents)
            Drafts.markSent(db, draftId, cardSummary(draft))
            Unanswered.answered(db, emailThreadId)
            // So that the poller doesn't take it as an answer to a message that comes in before it is polled.
            Poller.markDelivered(db, messageId)
            publishDraftChanged(bb, bbThreadId, draftId)
            val notice =
              s"""The user reviewed and sent email draft $draftId from the Email panel.
                 |To: ${to.mkString(", ")}
                 |Subject: $subject
                 |AgentMail thread: $emailThreadId, message: $messageId. Replies will be delivered back to this thread.""".stripMargin
            Poller.deliverToThread(bb, bbThreadId, notice).failed.foreach { e =>
              bb.log.warn(s"failed to notify thread $bbThreadId of sent draft: ${e.getMessage}")
            }
            js.Dynamic.literal("messageId" -> messageId, "emailThreadId" -> emailThreadId)
        }

  private def discardDraft(
      bb: BbApi,
      settings: BbSettingsHandle,
      db: SqliteDb,
      draftId: String
  ): Future[js.Dynamic] =
    Drafts.pending(db, draftId) match
      case Left(reason) => rejected(reason)
      case Right(row) =>
        clientFromSettings(settings).flatMap { client =>
          client.deleteDraft(draftId).map { _ =>
            Drafts.markDiscarded(db, draftId)
            publishDraftChanged(bb, str(row.bb_thread_id), draftId)
            js.Dynamic.literal("ok" -> true)
          }
        }

object Poller:
  private def metaGet(db: SqliteDb, key: String): Option[String] =
    db.prepare("SELECT value FROM meta WHERE key = ?").get(key).toOption.map(row => str(row.value))

  private def metaSet(db: SqliteDb, key: String, value: String): Unit =
    val _ = db
      .prepare("INSERT INTO meta (key, value) VALUES (?, ?) ON CONFLICT (key) DO UPDATE SET value = excluded.value")
      .run(key, value)

  def ensureCursor(db: SqliteDb): Unit =
    if metaGet(db, "cursor").isEmpty then metaSet(db, "cursor", new js.Date().toISOString())

  private def isDelivered(db: SqliteDb, messageId: String): Boolean =
    db.prepare("SELECT 1 FROM delivered_messages WHERE message_id = ?").get(messageId).isDefined

  def markDelivered(db: SqliteDb, messageId: String): Unit =
    val _ = db.prepare("INSERT OR IGNORE INTO delivered_messages (message_id) VALUES (?)").run(messageId)

  /** `continued` is the known email thread the message was matched to by subject and sender, if it was. */
  private def formatInbound(
      db: SqliteDb,
      full: js.Dynamic,
      agentmailThreadId: String,
      continued: Option[KnownEmailThread]
  ): String =
    val from    = str(full.selectDynamic("from"))
    val subject = str(full.subject)
    val (text, shortened) = newText(full)
    val body = if text.nonEmpty then text else "(no text body)"
    val shortenedNote =
      if !shortened then ""
      else
        s"""
           |
           |(Only the new text; the quoted history is left out. The whole email is in the Email panel and in `bb agentmail read --thread $agentmailThreadId --full`.)""".stripMargin
    val attachments = full.attachments
      .asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
      .map { list =>
        if list.isEmpty then ""
        else
          list
            .map(a =>
              s"- ${str(a.filename)}: bb agentmail attachment --message ${str(full.message_id)} --attachment ${str(a.attachment_id)} --out /path/to/save"
            )
            .mkString("\nAttachments:\n", "\n", "")
      }
      .getOrElse("")
    val matchNote = continued.fold("") { original =>
      s"""
         |
         |AgentMail filed this email as a new email thread, not in email thread ${original.agentmailThreadId} ("${original.subject}"). It was taken as part of that one because its subject contains that subject and its sender's domain is one that thread corresponded with.""".stripMargin
    }
    val warningLine = authenticationWarning(full).fold("")(w => s"$w\n")
    val messageId   = str(full.message_id)
    val unansweredNote =
      if !Unanswered.isWaitingOn(db, agentmailThreadId, messageId) then ""
      else
        s"""
           |
           |This email is on the user's list of unanswered email until a reply is sent. If it plainly needs none (a thank-you that ends the conversation, an automatic notice, a message meant for someone else on it), call agentmail_no_reply_needed with thread $agentmailThreadId, message $messageId and the reason. If it asks, requests or reports anything, or you are unsure, leave it on the list.""".stripMargin
    s"""Email received via AgentMail.
       |${warningLine}From: $from
       |Subject: $subject
       |
       |$body$shortenedNote$attachments$matchNote
       |
       |To reply by email: call the agentmail_reply tool with thread $agentmailThreadId (it files a draft the user reviews and sends from the Email panel).$unansweredNote""".stripMargin

  /** Bare addresses of everyone on an inbound message other than the inbox. */
  private def correspondentsOf(full: js.Dynamic, inbox: String): List[String] =
    val inboxAddress = EmailAddress.bare(inbox)
    (str(full.selectDynamic("from")) :: strArray(full.reply_to) ++ strArray(full.to) ++ strArray(full.cc))
      .flatMap(EmailAddress.bare)
      .distinct
      .filterNot(inboxAddress.contains)

  def deliverToThread(bb: BbApi, bbThreadId: String, text: String)(using ExecutionContext): Future[Unit] =
    bb.sdk.threads.get(js.Dynamic.literal("threadId" -> bbThreadId)).toFuture.flatMap { thread =>
      val archived = thread.archivedAt.asInstanceOf[Any] != null
      val unarchive =
        if archived then bb.sdk.threads.unarchive(js.Dynamic.literal("threadId" -> bbThreadId)).toFuture.map(_ => ())
        else Future.unit
      unarchive.flatMap { _ =>
        bb.sdk.threads
          .send(
            js.Dynamic.literal(
              "threadId" -> bbThreadId,
              "mode"     -> "auto",
              "input"    -> js.Array(js.Dynamic.literal("type" -> "text", "text" -> text))
            )
          )
          .toFuture
          .map(_ => ())
      }
    }

  /** Whether bb refused a message because the thread's environment is gone: destroyed, or never attached. */
  private def isEnvironmentGone(error: Throwable): Boolean = error match
    case js.JavaScriptException(e) => str(e.asInstanceOf[js.Dynamic].code) == "thread_environment_unavailable"
    case _                         => false

  /** Delivers `text` to the bb thread that owns its email thread. When bb refuses because that thread's environment is
    * gone, starts a new thread titled `title` in its project with `text` instead, and gives it every email thread the
    * old one owned. Returns the bb thread that got `text`.
    */
  private def deliverToOwner(bb: BbApi, db: SqliteDb, owner: String, title: String, text: String)(using
      ExecutionContext
  ): Future[String] =
    deliverToThread(bb, owner, text).map(_ => owner).recoverWith {
      case e if isEnvironmentGone(e) =>
        val note =
          s"""This email belongs to bb thread $owner, but that thread can't take messages: its environment is gone. So it started this thread, which owns $owner's email threads from now on. Their earlier messages are in the Email panel and in `bb agentmail read`."""
        for
          old       <- bb.sdk.threads.get(js.Dynamic.literal("threadId" -> owner)).toFuture
          spawnedId <- spawnThread(bb, str(old.projectId), title, s"$text\n\n$note")
        yield
          Mapping.reassignAll(db, from = owner, to = spawnedId)
          publishChanged(bb, owner)
          bb.log.info(s"bb thread $owner can't take messages (its environment is gone); its email threads now belong to $spawnedId")
          spawnedId
    }

  /** Spawns a bb thread in `projectId` that starts with `prompt` and owns the email thread. Returns its id. */
  private def spawnOwner(
      bb: BbApi,
      db: SqliteDb,
      full: js.Dynamic,
      agentmailThreadId: String,
      projectId: String,
      prompt: String,
      correspondents: List[String]
  )(using ExecutionContext): Future[String] =
    val subject = str(full.subject)
    val from    = str(full.selectDynamic("from"))
    spawnThread(bb, projectId, emailThreadTitle(subject, from), prompt).map { spawnedId =>
      Mapping.record(db, agentmailThreadId, spawnedId, str(full.message_id), subject, from, correspondents)
      spawnedId
    }

  /** What a thread in the personal project is asked to do with an email nothing else claimed. */
  private def sortingInstructions(agentmailThreadId: String): String =
    s"""This email reached the agent inbox, but no bb thread owns its email thread and no address on it is listed as a client of a project, so it came here, to the personal project, to be sorted. Before working on it, find where it belongs:
       |
       |- If it continues work an existing bb thread is doing, look for that thread (`bb thread search WORDS`, `bb thread list`) and move the email there: call agentmail_move with thread $agentmailThreadId and `to` that bb thread's id. That thread gets the email, and later replies in this email thread go to it too. Then archive this thread: `bb thread archive --self`.
       |- If it is new work for one of the user's projects (`bb project list`), start a thread there with it: call agentmail_move with thread $agentmailThreadId and `project`. Then ask the user whether to list the sender's address or domain as a client of that project, so that email from them goes straight there; only if they agree, call agentmail_clients with action add.
       |- If you can't tell where it belongs, or whether it needs any work, ask the user.""".stripMargin

  /** Starts a bb thread for a message no known email thread continues: in the project its addresses are listed as a
    * client of, else in the personal project, asked to sort it. Returns the bb thread id.
    */
  private def spawnForUnmatched(
      bb: BbApi,
      db: SqliteDb,
      full: js.Dynamic,
      agentmailThreadId: String,
      correspondents: List[String]
  )(using ExecutionContext): Future[String] =
    listProjects(bb).flatMap { projects =>
      val text   = formatInbound(db, full, agentmailThreadId, None)
      val listed = ClientProjects.projectFor(str(full.selectDynamic("from")), correspondents, Clients.all(db))
      listed.flatMap(id => projects.find(p => str(p.id) == id)) match
        case Some(project) =>
          val note =
            s"""This email started a new thread here because an address on it is listed as a client of this project (`bb agentmail clients`)."""
          spawnOwner(bb, db, full, agentmailThreadId, str(project.id), s"$text\n\n$note", correspondents)
        case None =>
          listed.foreach(id => bb.log.warn(s"client project $id no longer exists; sorting email thread $agentmailThreadId"))
          projects.find(p => str(p.kind) == "personal") match
            case None => Future.failed(AgentMailException("no personal project found for unmatched inbound email"))
            case Some(personal) =>
              val prompt = s"$text\n\n${sortingInstructions(agentmailThreadId)}"
              spawnOwner(bb, db, full, agentmailThreadId, str(personal.id), prompt, correspondents)
    }

  /** The received messages of an email thread, formatted as delivered, preceded by a note that it moved from `fromBbThread`. */
  private def movedText(db: SqliteDb, client: AgentMailClient, agentmailThreadId: String, fromBbThread: String)(using
      ExecutionContext
  ): Future[String] =
    client.getThread(agentmailThreadId).map { thread =>
      val received = thread.messages
        .asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]]
        .fold(List.empty[js.Dynamic])(_.toList)
        .filterNot(m => strArray(m.labels).contains("sent"))
      val messages = received.map(formatInbound(db, _, agentmailThreadId, None))
      (s"Email thread $agentmailThreadId was moved here from bb thread $fromBbThread; its email follows." :: messages)
        .mkString("\n\n")
    }

  /** Moves a recorded email thread to an existing bb thread: delivers its received email there, and later messages go
    * there too. Left explains why it could not.
    */
  def moveToThread(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb, agentmailThreadId: String, toBbThread: String)(
      using ExecutionContext
  ): Future[Either[String, String]] =
    Mapping.lookup(db, agentmailThreadId) match
      case None => Future.successful(Left(s"unknown email thread: $agentmailThreadId (see `bb agentmail threads --all`)"))
      case Some(row) if str(row.bb_thread_id) == toBbThread =>
        Future.successful(Left(s"email thread $agentmailThreadId already belongs to $toBbThread"))
      case Some(row) =>
        val fromBbThread = str(row.bb_thread_id)
        for
          client <- clientFromSettings(settings)
          text   <- movedText(db, client, agentmailThreadId, fromBbThread)
          _      <- deliverToThread(bb, toBbThread, text)
        yield
          Mapping.reassign(db, agentmailThreadId, toBbThread)
          publishChanged(bb, fromBbThread)
          publishChanged(bb, toBbThread)
          Right(s"Moved email thread $agentmailThreadId to $toBbThread, and delivered its email there.")

  /** Moves a recorded email thread to a new bb thread in `project` (an id or name) that starts with its received
    * email. Left explains why it could not.
    */
  def moveToProject(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb, agentmailThreadId: String, project: String)(
      using ExecutionContext
  ): Future[Either[String, String]] =
    Mapping.lookup(db, agentmailThreadId) match
      case None => Future.successful(Left(s"unknown email thread: $agentmailThreadId (see `bb agentmail threads --all`)"))
      case Some(row) =>
        val fromBbThread = str(row.bb_thread_id)
        listProjects(bb).flatMap { projects =>
          resolveProject(projects, project) match
            case Left(problem) => Future.successful(Left(problem))
            case Right(target) =>
              val title = emailThreadTitle(str(row.subject), str(row.counterparty))
              for
                client    <- clientFromSettings(settings)
                text      <- movedText(db, client, agentmailThreadId, fromBbThread)
                spawnedId <- spawnThread(bb, str(target.id), title, text)
              yield
                Mapping.reassign(db, agentmailThreadId, spawnedId)
                publishChanged(bb, fromBbThread)
                publishChanged(bb, spawnedId)
                Right(s"Moved email thread $agentmailThreadId to new thread $spawnedId in project ${str(target.name)}.")
        }

  /** Delivers a message whose email thread has no bb thread yet: to the bb thread of the known email thread it
    * continues by subject and sender, else to a new bb thread. Returns the bb thread id.
    */
  private def deliverUnmapped(bb: BbApi, db: SqliteDb, inbox: String, full: js.Dynamic)(using
      ExecutionContext
  ): Future[String] =
    val agentmailThreadId = str(full.thread_id)
    val messageId         = str(full.message_id)
    val subject           = str(full.subject)
    val from              = str(full.selectDynamic("from"))
    val correspondents    = correspondentsOf(full, inbox)
    UnthreadedReply.findOriginal(subject, from, Mapping.known(db)) match
      case Some(original) =>
        val text = formatInbound(db, full, agentmailThreadId, Some(original))
        deliverToOwner(bb, db, original.bbThreadId, emailThreadTitle(subject, from), text).map { owner =>
          Mapping.record(db, agentmailThreadId, owner, messageId, subject, from, correspondents)
          bb.log.info(
            s"email thread $agentmailThreadId matched by subject and sender to email thread ${original.agentmailThreadId}"
          )
          owner
        }
      case None =>
        spawnForUnmatched(bb, db, full, agentmailThreadId, correspondents)

  /** `ownAddresses` are the user's, bare. */
  private def processMessage(
      bb: BbApi,
      db: SqliteDb,
      client: AgentMailClient,
      inbox: String,
      ownAddresses: Set[String],
      item: js.Dynamic
  )(using ExecutionContext): Future[Unit] =
    val messageId = str(item.message_id)
    val labels    = strArray(item.labels)
    val from      = str(item.selectDynamic("from"))
    if isDelivered(db, messageId) then Future.unit
    else if labels.contains("sent") || from.contains(inbox) then
      markDelivered(db, messageId)
      Unanswered.answered(db, str(item.thread_id))
      Unanswered.publish(bb, db, str(item.thread_id))
      Future.unit
    else
      client.getMessage(messageId).flatMap { full =>
        val agentmailThreadId = str(full.thread_id)
        // Before the delivery, so that an email that can't be delivered is on the list all the same.
        EmailSide.of(from, labels, EmailAddress.bare(inbox).getOrElse(""), ownAddresses) match
          case EmailSide.User   => Unanswered.answered(db, agentmailThreadId)
          case EmailSide.Others => Unanswered.received(db, full)
        val deliver = Mapping.lookup(db, agentmailThreadId) match
          case Some(mapping) =>
            val title = emailThreadTitle(str(full.subject), str(full.selectDynamic("from")))
            deliverToOwner(bb, db, str(mapping.bb_thread_id), title, formatInbound(db, full, agentmailThreadId, None)).map {
              owner =>
                Mapping.recordLastMessage(db, agentmailThreadId, messageId)
                owner
            }
          case None => deliverUnmapped(bb, db, inbox, full)
        deliver.map { bbThreadId =>
          markDelivered(db, messageId)
          publishChanged(bb, bbThreadId)
          bb.log.info(s"delivered email message $messageId (thread $agentmailThreadId)")
        }
      }

  def poll(bb: BbApi, settings: BbSettingsHandle, db: SqliteDb)(using ExecutionContext): Future[Unit] =
    settings.get().toFuture.flatMap { s =>
      val apiKey = str(s.apiKey)
      val inbox  = str(s.inbox)
      if apiKey.isEmpty || inbox.isEmpty then Future.unit
      else
        val client       = AgentMailClient(apiKey, inbox)
        val ownAddresses = EmailAddress.splitList(str(s.ownAddresses)).flatMap(EmailAddress.bare).toSet
        // Normally set at load time; covers configuration changing without a reload.
        ensureCursor(db)
        metaGet(db, "cursor") match
          case None => Future.unit
          case Some(cursor) =>
            client.listMessages(limit = 100, after = Some(cursor)).flatMap { result =>
              val messages = result.messages.asInstanceOf[js.UndefOr[js.Array[js.Dynamic]]].map(_.toList).getOrElse(Nil)
              bb.log.debug(s"poll: cursor=$cursor count=${str(result.count)} got=${messages.size}")
              // The cursor only advances over messages processed successfully; after the
              // first failure it stays put so the failed message is retried next poll
              // (later successes are re-listed then but deduped via delivered_messages).
              messages
                .foldLeft(Future.successful((Option.empty[String], false))) { (acc, item) =>
                  acc.flatMap { case (cursor, failed) =>
                    processMessage(bb, db, client, inbox, ownAddresses, item)
                      .map { _ =>
                        val ts = str(item.timestamp)
                        if failed || ts.isEmpty then (cursor, failed) else (Some(ts), false)
                      }
                      .recover { case e =>
                        bb.log.warn(
                          s"failed to process message ${str(item.message_id)}: ${e.getMessage} (will retry next poll)"
                        )
                        (cursor, true)
                      }
                  }
                }
                .map { case (cursor, _) => cursor.foreach(metaSet(db, "cursor", _)) }
            }
    }
