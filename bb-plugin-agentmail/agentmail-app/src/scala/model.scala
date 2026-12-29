package agentmailapp

import scala.scalajs.js

// Facades for the plain-JS values that cross the app.tsx boundary: rpc result
// shapes (produced by the backend's Rpc object) and the props each exported
// component receives. Non-native traits suffice — these are read-only views
// of plain objects.

/** `(method, input) => Promise<result>` — the bb rpc call, bound in app.tsx. */
type RpcCall = js.Function2[String, js.Any, js.Promise[js.Any]]

trait DraftSummary extends js.Object:
  val draftId: String
  val to: js.Array[String]
  val cc: js.Array[String]
  val subject: String
  val text: String // Markdown
  val html: String // empty for a draft with no formatted version
  /** The html was written separately, not rendered from `text`. */
  val hasCustomHtml: Boolean
  /** The id of the message this draft replies to; empty for a draft that starts a conversation. */
  val inReplyTo: String
  val updatedAt: String
  val attachments: js.Array[String]

trait EmailThreadSummary extends js.Object:
  val emailThreadId: String
  val subject: String
  val counterparty: String

trait EmailStateResult extends js.Object:
  val drafts: js.Array[DraftSummary]
  val threads: js.Array[EmailThreadSummary]

trait EmailAttachment extends js.Object:
  val filename: String
  val attachmentId: String

trait EmailMessage extends js.Object:
  val messageId: String
  val from: String
  val to: js.Array[String]
  val cc: js.Array[String]
  val timestamp: String
  /** The whole body, with any quoted history. */
  val text: String
  val html: String // empty for a message with no formatted version
  /** The body without the quoted history AgentMail found in it. */
  val newText: String
  val newHtml: String
  val direction: String // "sent" | "received"
  val attachments: js.Array[EmailAttachment]
  /** For a message AgentMail labeled unauthenticated, a warning that its sender could be faked; else null. */
  val authenticationWarning: String | Null

/** The backend's `threadMessages` and `replyContext` result: an email thread's messages, oldest first, every address
  * on them but this inbox's, and this inbox's address.
  */
trait Conversation extends js.Object:
  val emailThreadId: String
  val messages: js.Array[EmailMessage]
  val participants: js.Array[String]
  val ownAddress: String // bare; empty when the inbox isn't configured

/** signal increments when a realtime change lands for this thread; components
  * refetch when it moves.
  */
trait PanelProps extends js.Object:
  val threadId: String
  val call: RpcCall
  val signal: Int

/** The backend's `draftCard` result. */
trait DraftCardResult extends js.Object:
  val status: String // "pending" | "sent" | "discarded" | "unknown"
  val ownerThreadId: js.UndefOr[String]
  val ownerTitle: js.UndefOr[String | Null]
  val summary: js.UndefOr[DraftCardSummary]
  val settledAt: js.UndefOr[Double] // unix seconds

trait DraftCardSummary extends js.Object:
  val to: js.Array[String]
  val cc: js.UndefOr[js.Array[String]] // absent from drafts sent before it was recorded
  val subject: String
  val preview: String
  val isReply: Boolean
  val attachmentCount: Int

/** threadId is the thread whose message holds the directive. signal
  * increments when a realtime change lands for the draft.
  */
trait DirectiveProps extends js.Object:
  val draft: js.UndefOr[String]
  val threadId: String
  val call: RpcCall
  val signal: Int
  /** Opens the Email panel of the given bb thread, titled with the thread's title, beside this thread. */
  val openEmailPanel: js.Function2[String, String | Null, Unit]

/** An email thread someone else wrote in. */
trait InboxEmail extends js.Object:
  val emailThreadId: String
  val messageId: String // the newest from someone else
  val sender: String
  val subject: String
  val snippet: String
  val receivedAt: Double // unix seconds
  /** Has waited so long that it needs attention first. */
  val urgent: Boolean
  /** A reply to it is drafted, but not sent. */
  val hasDraft: Boolean
  /** What came of an archived one, what a snoozed one still owes, or what one in the inbox is waiting for. */
  val note: String | Null
  val archivedBy: String | Null   // "user" | "agent" | "reply"; null unless archived
  val snoozedUntil: Double | Null // unix seconds; null unless snoozed
  val owner: EmailOwner | Null    // null until it is delivered to a bb thread

/** The bb thread that owns an email thread. */
trait EmailOwner extends js.Object:
  val threadId: String
  val title: String | Null
  val archived: Boolean

/** The backend's `inbox` result. */
trait InboxResult extends js.Object:
  val inbox: js.Array[InboxEmail]    // newest first
  val snoozed: js.Array[InboxEmail]  // the soonest to come back first
  val archived: js.Array[InboxEmail] // the last archived first
  val otherDrafts: js.Array[String]  // ids of pending drafts that reply to none of `inbox`

/** The backend's `emailThread` result. */
trait EmailThreadResult extends js.Object:
  val conversation: Conversation
  val drafts: js.Array[DraftSummary] // pending replies in it

/** signal increments when any email changes. */
trait EmailPageProps extends js.Object:
  val call: RpcCall
  val signal: Int
  /** The email thread shown; empty for none. */
  val selected: String
  val select: js.Function1[String, Unit]
  val openThread: js.Function1[String, Unit]

def errorMessage(e: Throwable): String =
  e match
    case js.JavaScriptException(err) => err.toString
    case other                       => Option(other.getMessage).getOrElse(other.toString)

extension (draft: DraftSummary) def isReply: Boolean = draft.inReplyTo.nonEmpty
