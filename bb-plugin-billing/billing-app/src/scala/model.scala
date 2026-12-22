package billingapp

import billingcore.{Confirmed, StretchState, SubmissionRecord, ThreadAccount, Wire, WireJs}

import scala.scalajs.js

// Read-only views of the plain objects the backend's Rpc returns and of the
// props app.tsx passes in. Non-native traits suffice for reading.

/** `(method, input) => Promise<result>`: the bb rpc call, bound in app.tsx. */
type RpcCall = js.Function2[String, js.Any, js.Promise[js.Any]]

trait Target extends js.Object:
  val projectId: String
  val projectName: String
  val taskId: String
  val taskName: String
  val customerId: String
  val customerName: String

trait ProjectZohoRow extends js.Object:
  val projectId: String
  val projectName: String
  val taskId: String
  val taskName: String
  val customerName: String

trait ProjectInfo extends js.Object:
  val projectId: String
  val name: String
  val notClientWork: Boolean
  val zoho: js.Array[ProjectZohoRow]

trait ProjectMappingsResult extends js.Object:
  val projects: js.Array[ProjectInfo]

trait RecorderInfo extends js.Object:
  val available: Boolean
  val error: String | Null
  val status: js.Dynamic

trait ZohoStatus extends js.Object:
  val configured: Boolean
  val missing: js.Array[String]

trait OverviewResult extends js.Object:
  val since: Double
  val now: Double
  val timeZone: String
  val zoneSource: String
  val zoho: ZohoStatus
  val summariesAvailable: Boolean

  /** `billingcore.ThreadAccount`s in their wire form. */
  val threads: js.Array[js.Any]
  val projects: js.Array[ProjectInfo]
  val warnings: js.Array[String]
  val recorder: RecorderInfo

trait WindowJs extends js.Object:
  val key: String
  val threadId: String
  val title: String
  val day: String
  val start: Double
  val end: Double
  val durationMs: Double
  val summary: String
  val fromModel: Boolean
  val excluded: Boolean

  /** The conversation during the stretch: the user's turns, the agent's replies, and the agent's work. */
  val messages: js.Array[UserMessageJs]

trait UserMessageJs extends js.Object:
  val at: Double
  val seq: String

  /** "User", "Agent", or "Work" (a command or tool the agent used). */
  val speaker: String
  val text: String

/** A `billingcore.SentThatDay`. */
trait SentBeforeJs extends js.Object:
  val exactMs: Double
  val minutes: Double

trait EntryJs extends js.Object:
  val day: String
  val exactMs: Double
  val billedMinutes: Double

  /** How many fewer minutes it bills than its own time rounded up: earlier sends that day billed them. */
  val lessMinutes: Double

  /** What was sent before for its project, task and day. */
  val sentBefore: SentBeforeJs
  val incrementMinutes: Int
  val logTime: String
  val notes: String
  val notesEdited: Boolean

  /** The notes are the model's paragraph for the day, not the stretch lines joined. */
  val notesFromModel: Boolean

trait HandEnteredJs extends js.Object:
  val timeEntryId: String
  val date: String
  val minutes: Double
  val taskName: String
  val userName: String
  val notes: String
  val billedStatus: String

/** A priced draft: the entries it would create, with their notes, and what stops it from being sent. */
trait PlanJs extends js.Object:
  /** A `billingcore.ThreadAccount` in its wire form. */
  val root: js.Any
  val target: Target | Null
  val timeZone: String
  val windows: js.Array[WindowJs]
  val entries: js.Array[EntryJs]
  val totalMs: Double
  val handEntered: js.Array[HandEnteredJs]
  val blockers: js.Array[String]

/** The drafts a set of stretches would go out in, each making one Zoho entry. */
trait EntriesJs extends js.Object:
  val plans: js.Array[PlanJs]

trait SentJs extends js.Object:
  /** `billingcore.SubmissionRecord`s in their wire form. */
  val submissions: js.Array[js.Any]

  /** Why the entries after these were not sent, or null when all were. */
  val failure: String | Null

/** A value of the wire that the page cannot do without, as `decode` reads it. One it cannot read is an error, never
  * taken for something else: what is billed depends on it.
  */
def required[A](value: js.Any, decode: Wire => Option[A]): A =
  decode(WireJs.fromJs(value)).getOrElse(
    throw IllegalStateException("This page cannot read what the billing plugin sent it. Reload the page.")
  )

/** What confirming the plan agrees to, read from the plan as the server sent it. */
def confirmedOf(plan: PlanJs): Confirmed = required(plan, Confirmed.decode)

trait LedgerStretchJs extends js.Object:
  val key: String
  val threadId: String
  val title: String
  val day: String
  val start: Double
  val end: Double
  val durationMs: Double

  /** How much of it is its thread's own to bill: all but what shared-stretch decisions gave away. */
  val keptMs: Double
  val summary: String
  val fromModel: Boolean

  /** A `billingcore.StretchState` in its wire form: read it with [[stateOf]]. */
  val state: js.Any
  val messages: js.Array[UserMessageJs]

def stateOf(l: LedgerStretchJs): StretchState = required(l.state, StretchState.decode)

trait SubmissionsResult extends js.Object:
  val timeZone: String

  /** `billingcore.SubmissionRecord`s in their wire form. */
  val submissions: js.Array[js.Any]

trait CatalogTask extends js.Object:
  val taskId: String
  val taskName: String

trait CatalogProject extends js.Object:
  val projectId: String
  val projectName: String
  val customerId: String
  val customerName: String
  val tasks: js.Array[CatalogTask]

trait CatalogResult extends js.Object:
  val fetchedAt: Double
  val projects: js.Array[CatalogProject]

trait OwnMapping extends js.Object:
  val kind: String
  val target: js.UndefOr[Target]
  val problem: js.UndefOr[String]

trait MappingResult extends js.Object:
  val threadId: String
  val title: String
  val own: OwnMapping

  /** A `billingcore.Resolved` in its wire form. */
  val resolved: js.Any

  /** The Zoho projects and tasks the thread's bb project bills to: the only ones it may choose. */
  val choices: js.Array[Target]

trait ReportLine extends js.Object:
  val threadId: String
  val title: String
  val minutes: Double
  val days: js.Array[String]
  val project: String
  val task: String

trait ReportResult extends js.Object:
  val customerId: String
  val customerName: String
  val from: String
  val to: String
  val totalMinutes: Double
  val markdown: String
  val lines: js.Array[ReportLine]

/** The latest message on the "billing" realtime channel; `seq` grows with each one. */
trait RealtimeEventJs extends js.Object:
  val seq: Int
  val payload: js.Any

trait ReviewPageProps extends js.Object:
  val call: RpcCall
  val subPath: String
  val navigate: js.Function1[String, Unit]
  val openThread: js.Function1[String, Unit]
  val event: RealtimeEventJs | Null

trait AssignPanelProps extends js.Object:
  val threadId: String
  val call: RpcCall

/** The pending `send-thread` interaction: the plan the backend showed, and how to answer it. */
trait SendThreadFormProps extends js.Object:
  val plan: PlanJs
  val submit: js.Function1[js.Any, Unit]
  val cancel: js.Function0[Unit]

def errorMessage(e: Throwable): String =
  e match
    case js.JavaScriptException(err) =>
      val d = err.asInstanceOf[js.Dynamic]
      val m = d.message.asInstanceOf[js.UndefOr[Any]].fold("")(_.toString)
      if m.nonEmpty then m else err.toString
    case other                       => Option(other.getMessage).getOrElse(other.toString)

def nullable[A](value: A | Null): Option[A] = Option(value.asInstanceOf[A])

/** `2:05 PM` of an instant in the given zone. */
def clock(ms: Double, timeZone: String): String =
  val format = js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(
    "en-US",
    js.Dynamic.literal("timeZone" -> timeZone, "hourCycle" -> "h12", "hour" -> "numeric", "minute" -> "2-digit")
  )
  format.format(new js.Date(ms)).asInstanceOf[String]

/** `2:05:32 PM` of an instant in the given zone. */
def clockSeconds(ms: Double, timeZone: String): String =
  val format = js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(
    "en-US",
    js.Dynamic.literal(
      "timeZone"  -> timeZone,
      "hourCycle" -> "h12",
      "hour"      -> "numeric",
      "minute"    -> "2-digit",
      "second"    -> "2-digit"
    )
  )
  format.format(new js.Date(ms)).asInstanceOf[String]

/** `Oct 18` of an instant in the given zone. */
def shortDay(ms: Double, timeZone: String): String =
  val format = js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(
    "en-US",
    js.Dynamic.literal("timeZone" -> timeZone, "month" -> "short", "day" -> "numeric")
  )
  format.format(new js.Date(ms)).asInstanceOf[String]

/** `2026-10-18`: the local calendar day of an instant in the given zone. */
def localDay(ms: Double, timeZone: String): String =
  val format = js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(
    "en-CA",
    js.Dynamic.literal("timeZone" -> timeZone, "year" -> "numeric", "month" -> "2-digit", "day" -> "2-digit")
  )
  format.format(new js.Date(ms)).asInstanceOf[String]

/** `Oct 18, 2:05 PM` of an instant in the given zone. */
def stamp(ms: Double, timeZone: String): String =
  val format = js.Dynamic.newInstance(js.Dynamic.global.Intl.DateTimeFormat)(
    "en-US",
    js.Dynamic.literal(
      "timeZone"  -> timeZone,
      "hourCycle" -> "h12",
      "month"     -> "short",
      "day"       -> "numeric",
      "hour"      -> "numeric",
      "minute"    -> "2-digit"
    )
  )
  format.format(new js.Date(ms)).asInstanceOf[String]

def hoursMinutes(ms: Double): String = billingcore.Durations.hoursMinutes(ms.toLong)

/** The session screen's signals. The server read them with the same parser, so a rejection here cannot happen in
  * practice; it would show no signals, which only takes away an aid.
  */
def signalsOf(screen: SessionScreenJs): Vector[activitycore.Signal] =
  activitycore.ActivityJson.signals(screen.asInstanceOf[js.Dynamic]).getOrElse(Vector.empty)

/** The accounts of a reply. Each is required: without its account a thread would pass for one that bills nobody. */
def accounts(values: js.Array[js.Any]): Vector[ThreadAccount] = values.toVector.map(required(_, ThreadAccount.decode))

/** The record behind a value of the wire; a value the codec does not know is dropped. */

def recordOf(value: js.Any): Option[SubmissionRecord]           = SubmissionRecord.decode(WireJs.fromJs(value))
def records(values: js.Array[js.Any]): Vector[SubmissionRecord] = values.toVector.flatMap(recordOf)

trait SessionRefJs extends js.Object:
  val start: Double
  val end: Double
  val threads: Int

  /** Unbilled time on threads that bill, in this session. */
  val unbilledMs: Double

/** One billing root's shared stretches in a session, decided or not, from the root's own ledger. */
trait RootSharedJs extends js.Object:
  val root: String

  /** `billingcore.SharedBlock`s in their wire form. */
  val blocks: js.Array[js.Any]

trait SessionSharedJs extends js.Object:
  val roots: js.Array[RootSharedJs]

trait DecidedJs extends js.Object:
  /** How many shared stretches were decided. */
  val decided: Double

trait SessionScreenJs extends js.Object:
  val timeZone: String
  val now: Double
  val sessions: js.Array[SessionRefJs]

  /** Index into `sessions` of the one whose stretches follow, or -1 when there are none. */
  val current: Int

  /** `billingcore.ThreadAccount`s in their wire form. */
  val threads: js.Array[js.Any]
  val stretches: js.Array[LedgerStretchJs]

  /** When each submission was made, by id (epoch milliseconds). */
  val submissions: js.Dictionary[Double]

  /** The billing roots whose summaries are being written now. */
  val summarizing: js.Array[String]

  /** The recorded signals of the session's threads that start in it, as the activity recorder gives them: read them
    * with [[signalsOf]].
    */
  val signals: js.Array[js.Any]
