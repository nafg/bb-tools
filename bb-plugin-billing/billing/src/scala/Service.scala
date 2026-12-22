package billing

import activitycore.{AgentSpan, Window, Session, Sessions}

import bbplugin.Dyn.{number, str}
import bbplugin.{BbApi, BbSettingsHandle}
import billingcore.*
import threadsummariescore.WorkedStretch

import scala.collection.mutable
import scala.concurrent.{ExecutionContext, Future}
import scala.util.{Failure, Success}
import scala.scalajs.js

/** What bb knows about a thread that billing shows. */
final case class ThreadSummary(
  title: String,
  projectId: String,
  parentThreadId: Option[String],
  createdAt: Long,
  archivedAt: Option[Long],
  deleted: Boolean)

/** Whether a bb SDK failure is bb answering that the thread does not exist (it was deleted). */
def isThreadNotFound(error: Throwable): Boolean = error match
  case js.JavaScriptException(e) => str(e.asInstanceOf[js.Dynamic].code) == "thread_not_found"
  case _                         => false

/** The "To bill" view: every thread with recorded attention since `since`, resolved, with what is unbilled. */
final case class Overview(
  since: Long,
  now: Long,
  calendar: IntlCalendar,
  zoneSource: ZoneSource,
  threads: Vector[ThreadAccount],
  projectRules: Map[String, ProjectRule],
  warnings: Vector[String])

/** The sessions screen: the recent sessions, and for one of them every thread's stretches in their ledger state. */
final case class SessionScreenResult(
  now: Long,
  calendar: IntlCalendar,
  sessions: Vector[Session],
  /** What each session still has to bill: unbilled time on threads that bill, by the session's start. */
  unbilledMs: Map[Long, Long],
  chosen: Option[Session],
  threads: Vector[ThreadAccount],
  stretches: Vector[LedgerLine],
  titles: Map[String, String],
  /** When each submission was made, by its id, for "sent on" and "settled on". */
  submissionStamps: Map[String, Long],
  /** The billing roots whose summaries are being written now. */
  summarizing: Set[String],
  /** The recorded signals of the chosen session's threads that start in it. */
  signals: Vector[activitycore.Signal])

/** A window as the submission panel shows it: with its day, clock times, and one-line summary. */
final case class WindowLine(
  window: Window,
  summary: String,
  fromModel: Boolean,
  /** The conversation during the window, both sides, so the line can be checked against what happened. */
  messages: Vector[Message])

/** A dated Zoho entry a submission would create, or none when it bills no minutes. `lessMinutes` is how many fewer it
  * bills than `exactMs` rounded up alone, because rounding up earlier sends that day billed them. `notesFromModel` says
  * the notes are the model's paragraph for the day; otherwise they are the day's stretch lines joined, unless the user
  * edited them (`notesEdited`).
  */
final case class EntryLine(
  day: String,
  exactMs: Long,
  billedMinutes: Long,
  lessMinutes: Long,
  notes: String,
  notesEdited: Boolean,
  notesFromModel: Boolean)

/** A hand-entered Zoho entry on one of the submission's dates that this plugin did not create. */
final case class HandEntered(entry: ZohoExistingEntry)

final case class PlanResult(
  root: ThreadAccount,
  covered: Vector[ThreadAccount],
  /** Threads under the root left out because they bill elsewhere or are not client work. */
  leftOut: Vector[(ThreadAccount, String)],
  target: Option[ZohoTarget],
  calendar: IntlCalendar,
  plan: SubmissionPlan,
  lines: Vector[WindowLine],
  entries: Vector[EntryLine],
  handEntered: Vector[HandEntered],
  handEnteredError: Option[String],
  /** Zoho timer runs and entries made from the covered threads on the plan's days, by thread. */
  zohoTraces: Vector[(String, ZohoTrace)],
  summariesAvailable: Boolean,
  /** Draftable stretches of the covered threads the draft leaves out: what stays unbilled if this is sent as is. */
  later: Vector[WindowLine],
  /** Every submission that covers any of the covered threads, newest first, so the panel can say what was sent. */
  history: Vector[SubmissionRecord],
  titles: Map[String, String]):
  /** What confirming this plan agrees to. */
  def confirmed: Confirmed = Confirmed(target, entries.map(e => Confirmed.Entry(e.day, e.billedMinutes, e.notes)))

/** One stretch of the ledger as the page shows it: its state, its line, and the conversation during it. */
final case class LedgerLine(stretch: LedgerStretch, summary: String, fromModel: Boolean, messages: Vector[Message]):
  def key: String = stretch.key

/** The thread ledger: every stretch of the recording of `root` and of the subthreads that bill with it, each with its
  * state, plus everything a draft on it needs. The draft is a set of stretch keys; `draft` prices it.
  */
final case class LedgerResult(
  root: ThreadAccount,
  covered: Vector[ThreadAccount],
  leftOut: Vector[(ThreadAccount, String)],
  target: Option[ZohoTarget],
  calendar: IntlCalendar,
  stretches: Vector[LedgerLine],
  /** Shared stretches touching any draftable stretch, decided or not. */
  blocks: Vector[(OverlapBlock, Option[Allocation])],
  history: Vector[SubmissionRecord],
  handEntered: Vector[HandEntered],
  handEnteredError: Option[String],
  summariesAvailable: Boolean,
  titles: Map[String, String],
  /** The day-split recording of every thread involved, for the shared-time arithmetic of a draft. */
  recording: Vector[DayInterval],
  /** Whether a thread of the ledger or of its shared stretches is client work. */
  bills: String => Boolean,
  projectId: String):
  def coveredIds: Vector[String] = covered.map(_.threadId)

final class Service(
  bb: BbApi,
  settings: BbSettingsHandle,
  store: Store,
  recorder: Recorder,
  mappings: Mappings,
  projectMappings: ProjectMappings,
  zoho: Zoho,
  summaries: Summaries,
  conversation: Conversation,
  changes: ChangeFeed
)(using ExecutionContext):
  changes.keep(dropAffected)
  private val cache = mutable.Map.empty[String, ThreadSummary]

  /** A thread's conversation is read from bb's timeline once and kept while nothing new can be in it: until the thread
    * has recorded activity (attention, or an agent turn the user set going) that ended after the read, or at most
    * [[ConversationTtlMs]], which bounds what the recorder does not see. A stretch is cut on recorded activity, so a
    * conversation read after the thread's last activity ended already holds everything said inside any stretch. An
    * archived thread's is kept until a thread is unarchived (see [[forgetArchived]]): nothing is said in an archived
    * thread.
    */
  private val conversations         = mutable.Map.empty[String, (Double, Future[Vector[Message]])]
  private val archivedConversations = mutable.Map.empty[String, Future[Vector[Message]]]
  private val ConversationTtlMs     = 10 * 60_000.0

  /** How long after recorded activity ends its rows may still be written: the recorder's lag. */
  private val ActivitySettleMs = 60_000.0

  /** When each thread's latest recorded activity ended, as far as the recordings read so far tell. */
  private val activityEnd = mutable.Map.empty[String, Double]

  private def noteActivity(threadId: String, end: Long): Unit =
    if activityEnd.get(threadId).forall(_ < end) then activityEnd.update(threadId, end.toDouble)

  /** The thread's conversation, holding at least everything said until `through`. */
  private def conversationOf(threadId: String, through: Long = Long.MaxValue): Future[Vector[Message]] =
    archivedConversations.get(threadId) match
      case Some(f) => f
      case None    =>
        val now = js.Date.now()
        conversations.get(threadId).filter((at, _) =>
          (now - at < ConversationTtlMs || at >= through + ActivitySettleMs) && activityEnd.get(threadId).forall(end => at >= math.min(end, through.toDouble) + ActivitySettleMs)
        ) match
          case Some((_, f)) => f
          case None         =>
            val f = threadSummary(threadId).flatMap { summary =>
              val read = conversation.of(threadId).recoverWith { case e =>
                Future.failed(
                  new RuntimeException(s"Reading the conversation of thread $threadId failed: ${errorMessage(e)}", e)
                )
              }
              if summary.archivedAt.isDefined then
                archivedConversations.update(threadId, read)
                read.failed.foreach(_ => archivedConversations.remove(threadId))
              read
            }
            conversations.update(threadId, (now, f))
            f.failed.foreach(_ => conversations.remove(threadId))
            f

  /** The thread's conversation as last read, when it was: what was said since comes with a read begun behind it. */
  private def conversationSoFar(threadId: String): Future[Vector[Message]] =
    val kept = conversations.get(threadId).map(_._2).filter(_.value.exists(_.isSuccess))
    val now  = conversationOf(threadId)
    kept.getOrElse(now)

  /** Drops what is kept for archived threads (their summaries and conversations), one of which may have just been
    * unarchived.
    */
  def forgetArchived(): Unit =
    cache.clear()
    archivedConversations.clear()

  /** How long a window may run before it is cut at a message boundary. */
  private val WindowMaxMs = 60 * 60_000L

  def incrementMinutes(): Future[Int] =
    settings.get().toFuture.map(s =>
      str(s.billingIncrementMinutes).toDoubleOption.map(_.toInt).filter(_ >= 1).getOrElse(1)
    )

  def calendar(): Future[(IntlCalendar, ZoneSource)] =
    zoho.timeZone().map((zone, source) => (IntlCalendar.of(zone), source))

  def recorderStatus(): Future[RecorderStatus] = recorder.status()

  def summariesAvailable(): Future[Boolean] = summaries.available()

  /** How long one listing of the open threads answers for all of them. */
  private val OpenThreadsTtlMs = 60_000.0
  private val OpenThreadsPage  = 500
  private var openThreadsRead: Option[(Double, Future[Map[String, ThreadSummary]])] = None

  /** Every thread that is not archived, hidden ones included, by id: one listing, kept a minute. A screen looks up
    * hundreds of threads at once, and bb has no lookup of many threads by id. A failed listing is an empty map, so each
    * thread is then looked up alone.
    */
  private def openThreads(): Future[Map[String, ThreadSummary]] =
    val now = js.Date.now()
    openThreadsRead.filter((at, _) => now - at < OpenThreadsTtlMs) match
      case Some((_, f)) => f
      case None         =>
        def page(offset: Int, acc: Vector[js.Dynamic]): Future[Vector[js.Dynamic]] =
          bb.sdk.threads
            .list(js.Dynamic.literal("includeHidden" -> true, "limit" -> OpenThreadsPage, "offset" -> offset))
            .toFuture
            .flatMap { rows =>
              val got = rows.asInstanceOf[js.Array[js.Dynamic]].toVector
              if got.size < OpenThreadsPage then Future.successful(acc ++ got) else page(offset + got.size, acc ++ got)
            }
        val f = page(0, Vector.empty)
          .map(_.map(t => str(t.id) -> summaryOf(str(t.id), t)).toMap)
          .recover { case _ => Map.empty }
        openThreadsRead = Some((now, f))
        f

  private def summaryOf(threadId: String, thread: js.Dynamic): ThreadSummary =
    val title =
      Option(str(thread.title)).filter(_.nonEmpty).orElse(Option(str(thread.titleFallback)).filter(_.nonEmpty))
    ThreadSummary(
      title.getOrElse(threadId),
      str(thread.projectId),
      Option(str(thread.parentThreadId)).filter(_.nonEmpty),
      number(thread.createdAt).fold(0L)(_.toLong),
      number(thread.archivedAt).map(_.toLong),
      deleted = false
    )

  /** A thread's title, project, parent, and dates. An open thread's come from [[openThreads]]; an archived thread's
    * are cached for the plugin's lifetime once it has a title (an open thread's title and archive state can still
    * change).
    */
  def threadSummary(threadId: String): Future[ThreadSummary] =
    cache.get(threadId) match
      case Some(t) => Future.successful(t)
      case None    =>
        openThreads().flatMap { open =>
          open.get(threadId).fold(readThreadSummary(threadId))(Future.successful)
        }

  private def readThreadSummary(threadId: String): Future[ThreadSummary] =
    bb.sdk.threads
      .get(js.Dynamic.literal("threadId" -> threadId))
      .toFuture
      .map { thread =>
        val summary = summaryOf(threadId, thread)
        if summary.title != threadId && summary.archivedAt.isDefined then cache.update(threadId, summary)
        summary
      }
      .recover {
        case e if isThreadNotFound(e) =>
          val deleted = ThreadSummary(threadId, "", None, 0L, None, deleted = true)
          cache.update(threadId, deleted)
          deleted
        case _                        => ThreadSummary(threadId, "", None, 0L, None, deleted = false)
      }

  /** How long a read of the recording answers narrower reads: a screen reads it for several ledgers at once, and again
    * after each change made on it. Only what was recorded since is missing.
    */
  private val RecordingReuseMs = 60_000.0

  /** A read of the recording: when it began, the range `[from, to)` asked for, and the intervals, clipped to it. */
  private final case class RecordingRead(at: Double, from: Long, to: Long, intervals: Future[Either[String, Vector[Interval]]])
  private var recordingRead: Option[RecordingRead] = None

  /** The recorded intervals from `from` to `to`, clipped to it as the recorder clips them, without the time already
    * sent for another thread (see [[Intervals.withoutSentElsewhere]]): what was sent stands, so it is never shared.
    */
  private def recordedIntervals(from: Long, to: Long): Future[Either[String, Vector[Interval]]] =
    recording(from, to).map(_.map { all =>
      Intervals.withoutSentElsewhere(all, Coverage.of(ledgerOf().covering.filter(_.billed).map(_.span)))
    })

  /** The recorded intervals from `from` to `to`, clipped to it as the recorder clips them, each thread's latest noted
    * for [[conversationOf]]. A read begun in the last [[RecordingReuseMs]] answers it when it reached as far back and
    * as far on, or on to within a second of when it was made (nothing is recorded after then).
    */
  private def recording(from: Long, to: Long): Future[Either[String, Vector[Interval]]] =
    val now = js.Date.now()
    recordingRead.filter(r => now - r.at < RecordingReuseMs && r.from <= from && r.to >= math.min(to, r.at - 1000)) match
      case Some(wider) =>
        wider.intervals.map(_.map(_.flatMap { i =>
          val start = math.max(i.start, from)
          val end   = math.min(i.end, to)
          Option.when(start < end)(Interval(i.threadId, start, end))
        }))
      case None        =>
        val read = recorder.intervals(from, to).map(_.map { all =>
          all.foreach(i => noteActivity(i.threadId, i.end))
          all
        })
        recordingRead = Some(RecordingRead(now, from, to, read))
        read

  /** The threads among `ids` that were deleted. */
  private def deletedAmong(ids: Vector[String]): Future[Set[String]] =
    Future.traverse(ids.distinct)(t => threadSummary(t).map(sm => Option.when(sm.deleted)(t))).map(_.flatten.toSet)

  /** `intervals` without those of deleted threads. */
  private def ofLiveThreads(intervals: Vector[Interval]): Future[Vector[Interval]] =
    deletedAmong(intervals.map(_.threadId)).map(deleted => intervals.filterNot(i => deleted(i.threadId)))

  /** The recorded intervals from `from` to `to`, without those of deleted threads. */
  private def intervalsOfLiveThreads(from: Long, to: Long): Future[Either[String, Vector[Interval]]] =
    recordedIntervals(from, to).flatMap {
      case Left(error) => Future.successful(Left(error))
      case Right(all)  => ofLiveThreads(all).map(Right(_))
    }

  /** The agent turns the user set going from `from` to `to`, without those of deleted threads. They only decide how
    * sessions group stretches, so a recorder that cannot list them leaves them out rather than failing the screen.
    */
  private def agentSpansOfLiveThreads(from: Long, to: Long): Future[Vector[AgentSpan]] =
    agentSpans(from, to).flatMap {
      case Left(_)      => Future.successful(Vector.empty)
      case Right(spans) =>
        spans.foreach(s => noteActivity(s.threadId, s.end))
        deletedAmong(spans.map(_.threadId)).map(deleted => spans.filterNot(s => deleted(s.threadId)))
    }

  /** How far before the last read agent turns are read again: a turn that ended before then no longer changes. */
  private val AgentSpansTailMs     = 10 * 60_000L
  /** How often the agent turns are read whole anyway, for what the recorder learns about past turns later. */
  private val AgentSpansFullReadMs = 10 * 60_000L
  /** A read of agent turns: when they were last read whole, the range `[from, to)` they cover, and the turns. */
  private final case class AgentSpansRead(wholeAt: Long, from: Long, to: Long, spans: Vector[AgentSpan])
  private var agentSpansRead: Option[AgentSpansRead] = None

  /** The agent turns reaching into `[from, to)`. Thirty days of them are many thousands, so after a whole read only the
    * turns reaching past [[AgentSpansTailMs]] before the last read are asked for, and the rest kept from it.
    */
  private def agentSpans(from: Long, to: Long): Future[Either[String, Vector[AgentSpan]]] =
    def within(spans: Vector[AgentSpan]) = spans.filter(s => s.end > from && s.start < to)
    agentSpansRead match
      case Some(last) if from >= last.from && to - last.wholeAt < AgentSpansFullReadMs =>
        val cut = last.to - AgentSpansTailMs
        recorder.agentSpans(cut, to).map(_.map { tail =>
          val all = last.spans.filter(_.end <= cut) ++ tail
          agentSpansRead = Some(last.copy(to = to, spans = all))
          within(all)
        })
      case _                                                                            =>
        recorder.agentSpans(from, to).map(_.map { spans =>
          agentSpansRead = Some(AgentSpansRead(wholeAt = to, from = from, to = to, spans = spans))
          spans
        })

  def threadTitle(threadId: String): Future[String] = threadSummary(threadId).map(_.title)

  private def projectNames(): Future[Map[String, String]] =
    bb.sdk.projects
      .list(js.Dynamic.literal("includePersonal" -> true))
      .toFuture
      .map(_.toVector.map(p => str(p.id) -> str(p.name)).toMap)
      .recover { case _ => Map.empty }

  final case class Context(
    resolution: Resolution,
    summaries: Map[String, ThreadSummary],
    projectNames: Map[String, String],
    projectRules: Map[String, ProjectRule])

  /** Resolution of every listed thread with the context it needs: ancestors, summaries, project names and defaults. */
  def resolveWithContext(threadIds: Seq[String]): Future[Context] =
    for
      ancestry <- mappings.ancestors(threadIds)
      everyThread = (threadIds ++ ancestry.values.flatten).distinct.toVector
      summaries  <- Future.traverse(everyThread)(t => threadSummary(t).map(t -> _)).map(_.toMap)
      projects   <- projectNames()
      catalog    <- zoho.cachedCatalog()
      rules      <- projectMappings.rules(catalog)
      ruleOf = (t: String) => summaries.get(t).flatMap(sm => rules.get(sm.projectId))
      ruleFor = (t: String) => Mapping.projectRuleFor(t, ancestry.getOrElse(t, Vector.empty), ruleOf)
      resolution <- mappings.resolveAll(threadIds, ruleFor)
    yield Context(resolution, summaries, projects, rules)

  def resolve(threadId: String): Future[Resolved] =
    resolveWithContext(Seq(threadId)).map(_.resolution.resolved.getOrElse(threadId, Resolved.Unchosen))

  /** What the store says about every thread's recording: the submissions' spans and the struck-out stretches, as the
    * ledger cuts with them, and how many submissions touch each thread.
    */
  private final case class Covered(
    covering: Vector[CoveredBy],
    struck: Coverage,
    submissionsOf: String => Int)

  private def ledgerOf(): Covered =
    val struck = Coverage.of(store.leftOut())
    val subs   = store.submissionsOf(None)
    val counts = subs.flatMap(sub => sub.spans.map(_.threadId).distinct).groupMapReduce(identity)(_ => 1)(_ + _)
    Covered(
      subs.flatMap(sub => sub.spans.map(sp => CoveredBy(sub.id, billed = sub.sentTo.isDefined, sp))),
      struck,
      t => counts.getOrElse(t, 0)
    )

  /** The time decisions gave to other threads, on the days of `split`: every thread's recording, deleted ones included,
    * because a shared stretch is known by all the threads in it.
    */
  private def givenAwayIn(split: Seq[DayInterval]): GivenAway = GivenAway.of(Decisions.applying(split, store.decisions()))

  /** A reading of the recording: the intervals of threads that still exist, everyone's cut at local midnight (deleted
    * threads' too, since a shared stretch is known by all the threads in it), and the time decisions gave to others.
    */
  private final case class Recorded(live: Vector[Interval], everyones: Vector[DayInterval], gone: GivenAway)

  private def recorded(from: Long, to: Long, cal: IntlCalendar): Future[Either[String, Recorded]] =
    recordedIntervals(from, to).flatMap {
      case Left(error) => Future.successful(Left(error))
      case Right(all)  =>
        val everyones = Intervals.splitByDay(all, cal)
        ofLiveThreads(all).map(live => Right(Recorded(live, everyones, givenAwayIn(everyones))))
    }

  /** Everything recorded until some moment, cut at local midnight: where each thread bills, and every stretch in the
    * state its ledger gives it.
    */
  private final case class History(
    recorded: Recorded,
    split: Vector[DayInterval],
    windows: Vector[Window],
    context: Context,
    traces: Map[String, Vector[ZohoTrace]],
    stretches: Vector[LedgerStretch]):
    def bills(threadId: String): Boolean = billsTo(context, threadId).isDefined

  private def history(now: Long, cal: IntlCalendar): Future[Either[String, History]] =
    // From before anything was recorded, so no stretch is cut short and each has the same key here as in its ledger.
    recorded(0L, now, cal).flatMap {
      case Left(error) => Future.successful(Left(error))
      case Right(rec)  =>
        val split   = Intervals.splitByDay(rec.live, cal)
        val windows = split.map(i => Window(i.threadId, i.day, i.start, i.end))
        val ids     = windows.map(_.threadId).distinct
        for
          ctx    <- resolveWithContext(ids)
          led     = ledgerOf()
          billing = ids.filter(billsTo(ctx, _).isDefined)
          // What is still to bill leaves out time in Zoho by hand, so it takes the timer traces of every thread that
          // bills (their conversations are read once and kept for a couple of minutes).
          msgs   <- Future.traverse(billing)(t => conversationSoFar(t).map(t -> _)).map(_.toMap)
          traces <- timerTraces(ctx, cal, rec.live, billing, windows.map(_.day).distinct.sorted, msgs)
        yield Right(History(rec, split, windows, ctx, traces, Ledger.of(windows, led.covering, led.struck, rec.gone, traces)))
    }

  /** Everything worked and not paid for, from recorded time to unpaid invoice. Zoho is read afresh. */
  def outstanding(): Future[Either[String, Outstanding]] =
    val now  = js.Date.now().toLong
    val open = zoho.clientOrFail().flatMap(_.open()).map(Right(_)).recover { case e => Left(errorMessage(e)) }
    for
      (cal, _) <- calendar()
      read     <- history(now, cal)
      inZoho   <- open
    yield read.map { h =>
      val decisions = store.decisions()
      val unbilled  = h.stretches.filter(_.state == StretchState.Unbilled).map(_.window).groupBy(_.threadId)
      // What a send of all of these threads' unbilled time would bill, and what it would wait for.
      def unsent(threads: Vector[String], bills: String => Boolean): Unsent =
        Unsent.of(Submissions.plan(threads, threads.flatMap(unbilled), h.recorded.everyones, decisions, bills))
      val (client, rest) = unbilled.keys.toVector.partition(h.bills)
      val unchosen       = rest.filter(t => h.context.resolution.resolved.getOrElse(t, Resolved.Unchosen) == Resolved.Unchosen)
      val projectOf      = (t: String) => h.context.summaries.get(t).fold("")(sm => h.context.projectNames.getOrElse(sm.projectId, sm.projectId))
      Outstanding(
        today = cal.dayOf(now),
        noClient = unchosen.groupBy(projectOf).toVector.map { (name, threads) =>
          val time = unsent(threads, unchosen.toSet)
          // A stretch shared with a client thread waits for that client's decision, and is counted there.
          name -> time.copy(toDecide = time.toDecide.filterNot(_.threadIds.exists(h.bills)))
        }.filterNot(_._2.isEmpty).sortBy(_._1),
        unsent = client.flatMap(t => billsTo(h.context, t).map(z => ZohoPlace(z.customerId, z.customerName, z.projectName) -> t))
          .groupMap(_._1)(_._2).toVector.map((place, threads) => place -> unsent(threads, h.bills)).filterNot(_._2.isEmpty),
        zoho = inZoho
      )
    }

  /** The totals of a thread's own recording as the ledger would cut it, without the conversation (so no stretch is told
    * apart as in Zoho by hand).
    */
  private def totalsOf(threadId: String, led: Covered, gone: GivenAway, split: Seq[DayInterval]): Totals =
    Ledger.totals(Ledger.of(
      split.filter(_.threadId == threadId).map(i => Window(i.threadId, i.day, i.start, i.end)),
      led.covering,
      led.struck,
      gone,
      Map.empty
    ))

  private def account(
    threadId: String,
    ctx: Context,
    totals: Totals,
    submissions: Int,
    recording: Seq[Interval]): ThreadAccount =
    val summary = ctx.summaries.getOrElse(threadId, ThreadSummary(threadId, "", None, 0L, None, deleted = false))
    ThreadAccount(
      threadId = threadId,
      title = summary.title,
      projectId = summary.projectId,
      projectName = ctx.projectNames.getOrElse(summary.projectId, summary.projectId),
      parentThreadId = summary.parentThreadId,
      createdAt = summary.createdAt,
      archivedAt = summary.archivedAt,
      resolved = ctx.resolution.resolved.getOrElse(threadId, Resolved.Unchosen),
      totals = totals,
      submissions = submissions,
      firstActivity = recording.map(_.start).minOption,
      lastActivity = recording.map(_.end).maxOption
    )

  /** Submissions as the page, the CLI and the agent see them: with the threads' titles. */
  private def records(subs: Vector[Submission]): Future[Vector[SubmissionRecord]] =
    val threads = subs.flatMap(s => s.rootThreadId +: s.spans.map(_.threadId)).distinct
    Future.traverse(threads)(t => threadTitle(t).map(t -> _)).map(_.toMap).map { titles =>
      subs.map(s =>
        SubmissionRecord(
          id = s.id,
          rootThreadId = s.rootThreadId,
          rootTitle = titles.getOrElse(s.rootThreadId, s.rootThreadId),
          spans = s.spans.map(sp =>
            SubmissionSpan(sp.threadId, titles.getOrElse(sp.threadId, sp.threadId), sp.start, sp.end)
          ),
          sentTo = s.sentTo,
          createdAt = s.createdAt.toLong,
          entries = store.entriesOf(s.id)
        )
      )
    }

  /** Every thread with recorded attention since `since`, with its account over its whole recording. Ancestors without
    * attention appear too, so a thread shows under its parent.
    */
  def overview(since: Long): Future[Either[String, Overview]] =
    val now = js.Date.now().toLong
    calendar().flatMap { (cal, zoneSource) =>
      intervalsOfLiveThreads(since, now).flatMap {
        case Left(error)   => Future.successful(Left(error))
        case Right(recent) =>
          val threadIds = recent.map(_.threadId).distinct
          resolveWithContext(threadIds).flatMap { ctx =>
            // The account counts the whole recording, from before the oldest listed thread began.
            val from = threadIds.flatMap(t => ctx.summaries.get(t).map(_.createdAt - 24 * 3600_000L)).filter(_ > 0)
              .minOption.fold(since)(math.min(_, since))
            recorded(cal.dayStart(from), now, cal).map(_.map { case Recorded(all, _, gone) =>
              val split = Intervals.splitByDay(all, cal)
              val led   = ledgerOf()
              Overview(
                since = since,
                now = now,
                calendar = cal,
                zoneSource = zoneSource,
                threads = ctx.summaries.keys.toVector.map(t =>
                  account(
                    t,
                    ctx,
                    totalsOf(t, led, gone, split),
                    led.submissionsOf(t),
                    all.filter(_.threadId == t)
                  )
                ),
                projectRules = ctx.projectRules,
                warnings = ctx.resolution.warnings
              )
            })
          }
      }
    }

  /** How many conversations [[warm]] reads at once. */
  private val WarmBatch = 6

  /** Reads ahead what opening a session needs, so the first screens after a start do not wait for it: the session
    * screen's own inputs, then the conversations of the threads of every session with time still to bill, a few at a
    * time. Failures are ignored; a screen reads what it is missing.
    */
  def warm(): Future[Unit] =
    sessionScreen(None).flatMap {
      case Left(_)       => Future.unit
      case Right(screen) =>
        val ids = screen.sessions.filter(s => screen.unbilledMs.getOrElse(s.start, 0L) > 0).flatMap(_.threadIds).distinct
        ids.grouped(WarmBatch).foldLeft(Future.unit)((done, batch) =>
          done.flatMap(_ => Future.traverse(batch)(t => conversationOf(t).recover { case _ => Vector.empty }).map(_ => ()))
        )
    }.recover { case _ => () }

  /** The session screens being worked out, by the session asked for: the same one asked for again meanwhile (a page
    * and the warm-up after a start, say) waits for it instead of working it out again.
    */
  private val screensUnderWay = mutable.Map.empty[Option[Long], Future[Either[String, SessionScreenResult]]]

  /** Every session of all recorded attention, and the session holding `at` (else the oldest with time to bill) with
    * every thread's stretches in it. A stretch is a recorded interval cut at local midnight, in the ledger's state,
    * with the summary the ledger would show.
    */
  def sessionScreen(at: Option[Long]): Future[Either[String, SessionScreenResult]] =
    screensUnderWay.getOrElse(
      at, {
        val f = screenOf(at)
        screensUnderWay.update(at, f)
        f.onComplete(_ => screensUnderWay -= at)
        f
      }
    )

  private def screenOf(at: Option[Long]): Future[Either[String, SessionScreenResult]] =
    val now = js.Date.now().toLong
    calendar().flatMap { (cal, _) =>
      history(now, cal).zip(agentSpansOfLiveThreads(0L, now)).flatMap {
        case (Left(error), _)       => Future.successful(Left(error))
        case (Right(h), agentSpans) =>
          val sessions   = Sessions.of(h.windows, agentSpans)
          val unbilledMs = h.stretches
            .filter(l => l.state == StretchState.Unbilled && h.bills(l.window.threadId))
            .flatMap(l => Sessions.containing(sessions, l.window).map(_.start -> l.keptMs))
            .groupMapReduce(_._1)(_._2)(_ + _)
          // The session to open: the one asked for, else the oldest with something left to bill, else the latest.
          sessions.find(s => at.exists(a => s.start <= a && a <= s.end))
            .orElse(sessions.find(s => unbilledMs.getOrElse(s.start, 0L) > 0))
            .orElse(sessions.lastOption) match
            case Some(s) => sessionDetail(now, cal, h, sessions, unbilledMs, s).map(Right(_))
            case None    =>
              Future.successful(Right(SessionScreenResult(
                now, cal, sessions, unbilledMs, None, Vector.empty, Vector.empty, Map.empty, Map.empty, summarizing, Vector.empty
              )))
      }
    }

  /** The Zoho timer traces of each thread, as the thread ledger sees them: from the timer calls in its conversation,
    * a timer left running measured by the time Zoho logged for its entry. That entry is dated the day the timer
    * started, which may be before `days`, so the Zoho entries are read from each such day on, for each project the
    * threads bill to. Read only; nothing is written to Zoho.
    */
  private def timerTraces(
    ctx: Context,
    cal: IntlCalendar,
    all: Vector[Interval],
    ids: Vector[String],
    days: Vector[String],
    msgs: Map[String, Vector[Message]]): Future[Map[String, Vector[ZohoTrace]]] =
    val raw      = ids.map(t => t -> ZohoTrace.of(msgs.getOrElse(t, Vector.empty).flatMap(_.call))).toMap
    val handDays = (days ++ raw.values.flatten.collect { case ZohoTrace.TimerLeftRunning(s, _) => cal.dayOf(s) })
      .distinct.sorted
    Future.traverse(ids.flatMap(t => billsTo(ctx, t)).distinct)(z =>
      handEntered(Some(z), handDays).map(r => z -> r._1)
    ).map(_.toMap).map { hands =>
      raw.map { (t, own) =>
        t -> ZohoTrace.lengthened(
          own,
          left =>
            billsTo(ctx, t).flatMap(hands.get).flatMap(
              _.map(_.entry).find(e =>
                e.date == cal.dayOf(left.start) && e.notes.trim.nonEmpty && left.detail.contains(e.notes.trim)
              )
            ).map(_.minutes * 60_000L),
          all.filter(_.threadId == t).map(i => (i.start, i.end)),
          cal.nextDayStart
        )
      }.withDefaultValue(Vector.empty)
    }

  /** Where a thread bills, when it does. */
  private def billsTo(ctx: Context, threadId: String): Option[ZohoTarget] =
    ctx.resolution.resolved.get(threadId).flatMap(_.target)

  /** One session's threads and stretches, with the lines the ledger would show. */
  private def sessionDetail(
    now: Long,
    cal: IntlCalendar,
    h: History,
    sessions: Vector[Session],
    unbilledMs: Map[Long, Long],
    s: Session): Future[SessionScreenResult] =
    val inSplit = h.windows.filter(w => Sessions.containing(sessions, w).contains(s))
    val ids     = inSplit.map(_.threadId).distinct
    val days = inSplit.map(_.day).distinct.sorted
    // The dots are an aid: a recorder that cannot list signals leaves them out rather than failing the screen.
    val signals = recorder.signals(s.start, s.end).map(_.getOrElse(Vector.empty))
    for
      ctx    <- resolveWithContext(ids)
      msgs   <- Future.traverse(ids)(t => conversationOf(t, s.end).map(t -> _)).map(_.toMap)
      // The billing threads' traces are known already, read over the whole history; only the others are worked out.
      others  = ids.filterNot(h.traces.contains)
      traces <- timerTraces(ctx, cal, h.recorded.live, others, days, msgs).map(t => (h.traces ++ t).withDefaultValue(Vector.empty))
      sigs   <- signals
      led     = ledgerOf()
      // Long windows are cut at the user's message times exactly as the thread ledgers cut them, so a stretch here
      // has the key the same stretch has there.
      inSession = inSplit.flatMap(w =>
                    Windows.subdivide(
                      w,
                      msgs.getOrElse(w.threadId, Vector.empty).filter(_.speaker == Speaker.User).map(_.at),
                      WindowMaxMs
                    )
                  )
      stretches = Ledger.of(inSession, led.covering, led.struck, h.recorded.gone, traces)
      described <- summaries.lines(stretches.map(_.window))
    yield
      val titles    = ctx.summaries.map((t, sm) => t -> sm.title)
      val lines     = stretches.map { st =>
        val w      = st.window
        val inside = msgs.getOrElse(w.threadId, Vector.empty).filter(m => m.at >= w.start && m.at < w.end)
        LedgerLine(
          st,
          described.getOrElse(w.key, summaries.fallbackWindow(titles.getOrElse(w.threadId, w.threadId), inside)),
          described.contains(w.key),
          inside
        )
      }
      SessionScreenResult(
        now,
        cal,
        sessions,
        unbilledMs,
        Some(s),
        ctx.summaries.keys.toVector.map(t =>
          account(t, ctx, totalsOf(t, led, h.recorded.gone, h.split), led.submissionsOf(t), h.recorded.live.filter(_.threadId == t))
        ),
        lines,
        titles,
        store.submissionsOf(None).map(sub => sub.id -> sub.createdAt.toLong).toMap,
        summarizing,
        sigs.filter(g => ids.contains(g.threadId) && g.start >= s.start && g.start <= s.end)
      )

  /** The threads under `root`, every level, archived ones included. */
  private def descendants(root: String): Future[Vector[String]] =
    bb.sdk.threads.asInstanceOf[js.Dynamic]
      .experimental_listDescendants(js.Dynamic.literal(
        "threadIds"       -> js.Array(root),
        "includeArchived" -> true,
        "includeHidden"   -> true
      ))
      .asInstanceOf[js.Promise[js.Dynamic]]
      .toFuture
      .map(_.threads.asInstanceOf[js.Array[js.Dynamic]].toVector.flatMap(t =>
        t.descendantIds.asInstanceOf[js.Array[String]].toVector
      ))
      .recover { case _ => Vector.empty }

  /** The ledger of `root` and, when asked, of the subthreads that bill to the same place. */
  /** A ledger kept between requests: its result and the recording and subthreads it was computed from, and, once it is
    * computed, what it read. One still being computed (`inputs` empty) is dropped by any change, since it may have read
    * the store before it.
    */
  private final case class KeptLedger(
    sources: LedgerSources,
    result: Future[Either[String, LedgerResult]],
    inputs: Option[Inputs])

  /** What a ledger reads from outside this plugin's own store, which announces no changes: the recording, read from
    * `from` on, the root's subthreads, and the open threads' titles (bb tells plugins of no rename made by hand).
    */
  private final case class LedgerSources(
    from: Long,
    recording: Vector[Interval],
    subthreads: Vector[String],
    titles: Map[String, String]):
    /** True when nothing the ledger reading `inputs` used has moved since `earlier`. */
    def sameFor(inputs: Inputs, earlier: LedgerSources): Boolean =
      def of(r: Vector[Interval])         = r.filter(i => inputs.threadIds(i.threadId))
      def titled(t: Map[String, String])  = t.filter((id, _) => inputs.threadIds(id))
      subthreads == earlier.subthreads && of(recording) == of(earlier.recording) &&
        titled(titles) == titled(earlier.titles)

  private val keptLedgers = mutable.Map.empty[(String, Boolean), KeptLedger]

  /** Drops every kept ledger the changes touch. */
  private def dropAffected(batch: Vector[Change]): Unit =
    keptLedgers.filterInPlace((_, k) => k.inputs.exists(i => !i.affectedByAny(batch)))

  /** What a ledger read: its threads, those it shares stretches with, and the Zoho project it bills to. */
  private def inputsOf(l: LedgerResult): Inputs =
    Inputs(
      (l.root.threadId +: (l.coveredIds ++ l.leftOut.map(_._1.threadId) ++ l.blocks.flatMap(_._1.threadIds))).toSet,
      l.target.map(_.projectId).toSet
    )

  /** The recording from `from` on and the root's subthreads, as a ledger would read them now. */
  private def ledgerSources(root: String, subthreads: Boolean, from: Long): Future[Either[String, LedgerSources]] =
    for
      (cal, _) <- calendar()
      subs     <- if subthreads then descendants(root) else Future.successful(Vector.empty)
      read     <- recordedIntervals(from, cal.nextDayStart(js.Date.now().toLong))
      open     <- openThreads()
    yield read.map(LedgerSources(from, _, subs.sorted, open.view.mapValues(_.title).toMap))

  /** Where a ledger of `root` reads the recording from: the day before its oldest covered thread began. */
  private def ledgerFrom(l: LedgerResult): Long =
    l.calendar.dayStart(l.covered.map(_.createdAt - 24 * 3600_000L).minOption.getOrElse(0L))

  /** The thread's ledger: the one kept, while no change has touched what it read and its recording and subthreads are
    * as they were, else computed again and kept. A kept one also lets Zoho be read again behind it, so entries made in
    * Zoho by hand are noticed (see [[zohoEntries]]).
    */
  def ledger(root: String, subthreads: Boolean): Future[Either[String, LedgerResult]] =
    val key = (root, subthreads)
    keptLedgers.get(key) match
      case Some(k @ KeptLedger(_, result, Some(inputs))) =>
        result.value.flatMap(_.toOption).flatMap(_.toOption) match
          case Some(l) =>
            ledgerSources(root, subthreads, k.sources.from).flatMap {
              case Right(now) if now.sameFor(inputs, k.sources) =>
                val _ = handEntered(l.target, l.stretches.map(_.stretch.window.day).distinct)
                result
              case _                                            => computeAndKeep(key)
            }
          case None    => computeAndKeep(key)
      case Some(computing)                               => computing.result
      case None                                          => computeAndKeep(key)

  private def computeAndKeep(key: (String, Boolean)): Future[Either[String, LedgerResult]] =
    val (root, subthreads) = key
    // The sources are read before the ledger, so a kept ledger is never newer than what it is checked against.
    val computed = computeLedger(root, subthreads).flatMap {
      case Left(e)  => Future.successful((Left(e), None))
      case Right(l) => ledgerSources(root, subthreads, ledgerFrom(l)).map(s => (Right(l), s.toOption))
    }
    val result   = computed.map(_._1)
    val entry    = KeptLedger(LedgerSources(0L, Vector.empty, Vector.empty, Map.empty), result, None)
    keptLedgers.update(key, entry)
    computed.onComplete { done =>
      if keptLedgers.get(key).exists(_ eq entry) then
        done.toOption match
          case Some((Right(l), Some(sources))) => keptLedgers.update(key, KeptLedger(sources, result, Some(inputsOf(l))))
          case _                               => keptLedgers -= key
    }
    result

  private def computeLedger(root: String, subthreads: Boolean): Future[Either[String, LedgerResult]] =
    for
      (cal, _) <- calendar()
      subs     <- if subthreads then descendants(root) else Future.successful(Vector.empty)
      candidates = root +: subs
      ctx <- resolveWithContext(candidates)
      led        = ledgerOf()
      target     = billsTo(ctx, root)
      coveredIds = candidates.filter(t => target.nonEmpty && billsTo(ctx, t) == target)
      // The recording is read from before the oldest covered thread began up to now, on whole local days: stretches
      // and shared-stretch keys are cut on the recording itself, so a submission's edge or a cut inside a day never
      // moves a boundary, and cached lines and decisions keep matching.
      from = coveredIds.flatMap(t => ctx.summaries.get(t).map(_.createdAt - 24 * 3600_000L)).minOption.getOrElse(0L)
      intervals <- recordedIntervals(cal.dayStart(from), cal.nextDayStart(js.Date.now().toLong))
      result    <- intervals match
                     case Left(error) => Future.successful(Left(error))
                     case Right(raw)  =>
                       val split = Intervals.splitByDay(raw, cal)
                       val gone  = givenAwayIn(split)
                       Future.traverse(coveredIds)(t => conversationOf(t).map(t -> _)).map(_.toMap).flatMap { messages =>
                         // Long windows are cut at the user's message times, so each line is one stretch of work.
                         val withSplit = split.flatMap { i =>
                           if coveredIds.contains(i.threadId) then
                             Windows.subdivide(
                               Window(i.threadId, i.day, i.start, i.end),
                               messages.getOrElse(i.threadId, Vector.empty).filter(_.speaker == Speaker.User).map(_.at),
                               WindowMaxMs
                             ).map(w => DayInterval(w.day, w.threadId, w.start, w.end))
                           else Vector(i)
                         }
                         val windows   = withSplit.filter(i => coveredIds.contains(i.threadId)).map(i =>
                           Window(i.threadId, i.day, i.start, i.end)
                         )
                         val days      = windows.map(_.day).distinct.sorted
                         val rawTraces =
                           messages.map((t, ms) => t -> ZohoTrace.of(ms.flatMap(_.call))).withDefaultValue(Vector.empty)
                         for
                           hand <- handEntered(target, days)
                           // A timer the thread started and never stopped ran over the thread's recorded activity for
                           // as long as Zoho's entry for it logs: logged time, not clock time, since it may have paused.
                           traces    = rawTraces.map((t, trs) =>
                                         t -> ZohoTrace.lengthened(
                                           trs,
                                           left =>
                                             hand._1.map(_.entry).find(e =>
                                               e.date == cal.dayOf(left.start) && e.notes.trim.nonEmpty &&
                                                 left.detail.contains(e.notes.trim)
                                             ).map(_.minutes * 60_000L),
                                           raw.filter(_.threadId == t).map(i => (i.start, i.end)),
                                           cal.nextDayStart
                                         )
                                       ).withDefaultValue(Vector.empty)
                           stretches = Ledger.of(windows, led.covering, led.struck, gone, traces)
                           // Shared stretches that touch anything a draft could hold or a decision gave away, so every
                           // decision on the thread's open time can be seen and changed.
                           open      = stretches.filter(l =>
                                         l.state.draftable || l.state.isInstanceOf[StretchState.GivenAway]
                                       ).map(_.window)
                           // Shared stretches are cut on the recording as recorded, not as this ledger cut its own
                           // threads' long windows, so every ledger holding a stretch gives it the same key.
                           shared    = Submissions.plan(coveredIds, open, split, store.decisions(), billsTo(ctx, _).nonEmpty)
                           blocks    = shared.undecided.map(_ -> None) ++ shared.decided.map((b, a) => b -> Some(a))
                           others    = blocks.map(_._1).flatMap(_.threadIds).distinct.filterNot(coveredIds.contains)
                           otherSummaries     <- Future.traverse(others)(t => threadSummary(t).map(t -> _)).map(_.toMap)
                           // Whether the other threads of the shared stretches are client work: a stretch shared with
                           // another client thread has two client threads, not one.
                           othersCtx          <- resolveWithContext(others)
                           everyBills         = (t: String) => billsTo(ctx, t).orElse(billsTo(othersCtx, t)).nonEmpty
                           titles            = (ctx.summaries ++ otherSummaries).map((t, s) => t -> s.title)
                           described         <- summaries.lines(stretches.map(_.window))
                           lines             = stretches.map { st =>
                                                 val w      = st.window
                                                 val inside = messages.getOrElse(w.threadId, Vector.empty)
                                                   .filter(m => m.at >= w.start && m.at < w.end)
                                                 LedgerLine(
                                                   st,
                                                   described.getOrElse(
                                                     w.key,
                                                     summaries.fallbackWindow(titles.getOrElse(w.threadId, w.threadId), inside)
                                                   ),
                                                   described.contains(w.key),
                                                   inside
                                                 )
                                               }
                           available <- summaries.available()
                           history <- records(coveredIds.flatMap(t => store.submissionsOf(Some(t))).distinctBy(_.id)
                                        .sortBy(-_.createdAt))
                           // A covered thread's totals come from the ledger's own stretches (so in-Zoho time is told
                           // apart); any other thread's from its raw recording.
                           accountOf = (t: String) =>
                                         account(
                                           t,
                                           ctx,
                                           if coveredIds.contains(t) then
                                             Ledger.totals(stretches.filter(_.window.threadId == t))
                                           else totalsOf(t, led, gone, split),
                                           led.submissionsOf(t),
                                           raw.filter(_.threadId == t)
                                         )
                         yield Right(
                           LedgerResult(
                             root = accountOf(root),
                             covered = coveredIds.map(accountOf),
                             leftOut = subs.filterNot(coveredIds.contains).map(t =>
                               accountOf(t) -> (ctx.resolution.resolved.getOrElse(t, Resolved.Unchosen) match
                                 case r: Resolved.Billable => s"bills to ${Words.billsTo(r)}"
                                 case r                    => Words.billsTo(r)
                               )
                             ),
                             target = target,
                             calendar = cal,
                             stretches = lines,
                             blocks = blocks,
                             history = history,
                             handEntered = hand._1,
                             handEnteredError = hand._2,
                             summariesAvailable = available,
                             titles = titles,
                             recording = split,
                             bills = everyBills,
                             projectId = ctx.summaries.get(root).map(_.projectId).getOrElse("")
                           )
                         )
                       }
    yield result

  /** The lines of a draft: the ledger's draftable stretches whose keys are ticked. */
  private def draftLines(l: LedgerResult, keys: Set[String]): Vector[LedgerLine] =
    l.stretches.filter(ln => ln.stretch.state.draftable && keys(ln.key))

  /** The stretches of a draft as the summarizer sees them, and the days it would write notes for. */
  private def toDescribe(l: LedgerResult, keys: Set[String]): (Vector[Window], Vector[summaries.DayToNote]) =
    val chosen = draftLines(l, keys)
    val p = Submissions.plan(l.coveredIds, chosen.map(_.stretch.window), l.recording, store.decisions(), l.bills)
    val stretches = chosen.map(_.stretch.window)
    (
      stretches,
      p.totalsByDay.keys.toVector.sorted.map(day => summaries.DayToNote(day, stretches.filter(_.day == day)))
    )

  /** Writes the missing lines of the draft `pick` names on the ledger, and the notes of its days. */
  def summarize(root: String, subthreads: Boolean, pick: DraftPick): Future[Either[String, Unit]] =
    ledger(root, subthreads).flatMap {
      case Left(e)  => Future.successful(Left(e))
      case Right(l) =>
        val (stretches, days) = toDescribe(l, pick.keysOn(l.stretches.map(_.stretch)))
        summaries.describe(stretches, days)
          .map(Right(_))
          .recover { case e => Left(errorMessage(e)) }
          .map { result =>
            // A failed run may have written some of the lines.
            changes(Change.Summarized(stretches.map(_.threadId).toSet + root))
            result
          }
    }

  /** Writes the lines of the unbilled client stretches of every session that started after `doneThrough` and has
    * closed, oldest first; calls `done` with each session's start once its lines are written. A line that could not be
    * written is logged, and left to whoever asks for it.
    */
  def describeClosedSessions(doneThrough: Long, done: Long => Future[Unit]): Future[Unit] =
    val now  = js.Date.now().toLong
    val from = doneThrough - SessionLookbackMs
    intervalsOfLiveThreads(from, now).zip(agentSpansOfLiveThreads(from, now)).flatMap { (recorded, spans) =>
      val windows = recorded.fold(m => throw new RuntimeException(m), identity).map(i => Window(i.threadId, "", i.start, i.end))
      val closed  = Sessions.of(windows, spans).filter(s => s.start > doneThrough && now - s.end >= Sessions.DefaultGapMs)
      closed.foldLeft(Future.unit) { (prior, session) =>
        for
          _      <- prior
          screen <- sessionScreen(Some(session.start)).map(_.fold(m => throw new RuntimeException(m), identity))
          bills   = screen.threads.filter(_.billsTo.isDefined).map(_.threadId).toSet
          lacking = screen.stretches.filter(l => l.stretch.state == StretchState.Unbilled && !l.fromModel)
                      .map(_.stretch.window).filter(w => bills(w.threadId))
          failed <- summaries.writeLines(lacking)
          _       = failed.foreach(m => bb.log.warn(s"a closed session's lines were not all written: $m"))
          _       = if lacking.nonEmpty then changes(Change.Summarized(lacking.map(_.threadId).toSet))
          _      <- done(session.start)
        yield ()
      }
    }

  /** How far before a session its recording is read, so that it starts where it would over the whole recording. */
  private val SessionLookbackMs = 3L * 24 * 3600_000

  private var summarizing = Set.empty[String]

  /** Starts `summarize` for the page and answers at once; `BillingEvent` on the realtime channel says how it ended. A
    * run already going for the thread is left to finish.
    */
  def startSummaries(root: String, subthreads: Boolean, pick: DraftPick): Unit =
    if !summarizing(root) then
      summarizing += root
      summarize(root, subthreads, pick).map(_.fold(
        e => BillingEvent.SummariesFailed(root, e),
        _ => BillingEvent.SummariesWritten(root)
      ))
        .recover { case e => BillingEvent.SummariesFailed(root, errorMessage(e)) }
        .foreach { event =>
          summarizing -= root
          publish(event)
        }

  def publish(event: BillingEvent): Unit = bb.realtime.publish("billing", WireJs.toJs(event.encode))

  /** Prices a draft on the ledger: totals per day, the entries with their notes, and what is left for later. */
  def draft(l: LedgerResult, keys: Set[String]): Future[PlanResult] =
    val root   = l.root.threadId
    val chosen = draftLines(l, keys)
    val p = Submissions.plan(l.coveredIds, chosen.map(_.stretch.window), l.recording, store.decisions(), l.bills)
    for
      increment <- incrementMinutes()
      // Read again: the ledger may have been kept from before a line was written.
      described <- summaries.lines(l.stretches.map(_.stretch.window))
      line       = (ln: LedgerLine) =>
                     WindowLine(
                       ln.stretch.window,
                       described.getOrElse(ln.key, ln.summary),
                       described.contains(ln.key),
                       ln.messages
                     )
      lineVec    = chosen.map(line)
      overrides = store.notesOverrides(root)
      rootTitle = l.titles.getOrElse(root, root)
      sent      = l.target.fold(Map.empty[String, SentThatDay])(t => store.sentByDay(t.projectId, t.taskId))
      entries   = p.totalsByDay.toVector.sortBy(_._1).map { (day, ms) =>
                    val minutes = ZohoEntries.billedMinutes(ms, sent.getOrElse(day, SentThatDay.nothing), increment)
                    val less    = math.max(0, ZohoEntries.roundedUp(ms, increment) - minutes)
                    overrides.get(day) match
                      case Some(text) =>
                        EntryLine(
                          day,
                          ms,
                          minutes,
                          less,
                          text,
                          notesEdited = true,
                          notesFromModel = false
                        )
                      case None       =>
                        val dayLines  = lineVec.filter(_.window.day == day)
                        // The model's paragraph for exactly these lines, else the lines joined.
                        val fromModel = Option.when(dayLines.forall(_.fromModel))(
                          summaries.notes(day, dayLines.map(l => l.window -> l.summary))
                        ).flatten
                        val joined    = dayLines.map(_.summary).distinct match
                          case Vector() => rootTitle
                          case ls       => ZohoEntries.joinLines(ls)
                        EntryLine(
                          day,
                          ms,
                          minutes,
                          less,
                          fromModel.getOrElse(joined),
                          notesEdited = false,
                          notesFromModel = fromModel.isDefined
                        )
                  }
    yield PlanResult(
      root = l.root,
      covered = l.covered,
      leftOut = l.leftOut,
      target = l.target,
      calendar = l.calendar,
      plan = p,
      lines = lineVec,
      entries = entries,
      handEntered = l.handEntered.filter(h => entries.exists(_.day == h.entry.date)),
      handEnteredError = l.handEnteredError,
      zohoTraces = l.stretches.flatMap(ln =>
        ln.stretch.state match
          case StretchState.InZohoByHand(t) if entries.exists(e => traceOnDay(t, e.day, l.calendar)) =>
            Some(ln.stretch.window.threadId -> t)
          case _                                                                                     => None
      ).distinct,
      summariesAvailable = l.summariesAvailable,
      later = l.stretches.filter(ln => ln.stretch.state.draftable && !keys(ln.key)).map(line),
      history = l.history,
      titles = l.titles
    )

  /** The priced draft `pick` names on the thread's ledger. */
  def planOf(root: String, subthreads: Boolean, pick: DraftPick): Future[Either[String, PlanResult]] =
    ledger(root, subthreads).flatMap {
      case Left(e)  => Future.successful(Left(e))
      case Right(l) => draft(l, pick.keysOn(l.stretches.map(_.stretch))).map(Right(_))
    }

  /** True when the trace starts, ends, or was made on local day `day`. */
  private def traceOnDay(t: ZohoTrace, day: String, cal: Calendar): Boolean =
    t match
      case ZohoTrace.TimerRan(s, e, _)      => cal.dayOf(s) == day || cal.dayOf(e) == day
      case ZohoTrace.TimerLeftRunning(s, _) => cal.dayOf(s) == day

  /** For one past submission: what the sent range already had in Zoho from the threads' own timer calls, and the
    * pre-existing Zoho entries on the sent days, so a double billing can be seen.
    */
  final case class Audit(
    submission: SubmissionRecord,
    calendar: Calendar,
    titles: Map[String, String],
    /** Traces inside the spans the submission covers. */
    insideSentRange: Vector[(String, ZohoTrace)],
    /** Zoho entries on the sent days that this plugin did not create. */
    preExisting: Vector[ZohoExistingEntry],
    preExistingError: Option[String])

  def audit(submissionId: String): Future[Either[String, Audit]] =
    store.submission(submissionId) match
      case None    => Future.successful(Left(s"no submission $submissionId"))
      case Some(s) =>
        val entries = store.entriesOf(s.id)
        for
          (cal, _) <- calendar()
          threads = s.spans.map(_.threadId).distinct
          titles <- Future.traverse(threads)(t => threadTitle(t).map(t -> _)).map(_.toMap)
          convs  <- Future.traverse(threads)(t => conversation.of(t).map(t -> _))
          inside = convs.flatMap { (t, ms) =>
                     val mine = s.spans.filter(_.threadId == t)
                     ZohoTrace.of(ms.flatMap(_.call)).filter(tr => mine.exists(sp => tr.touches(sp.start, sp.end)))
                       .map(t -> _)
                   }
          days   = entries.map(_.day)
          existing <- (days.minOption, days.maxOption, s.sentTo) match
                        case (Some(from), Some(to), Some(target)) =>
                          zoho.clientOrFail().flatMap(_.timeEntries(from, to, target.projectId)).map { es =>
                            val mine = store.allEntryIds()
                            (
                              es.filterNot(e => mine(e.timeEntryId)).filter(e => days.contains(e.date)),
                              Option.empty[String]
                            )
                          }.recover { case e => (Vector.empty, Some(errorMessage(e))) }
                        case _ => Future.successful((Vector.empty, None))
          record   <- records(Vector(s)).map(_.head)
        yield Right(Audit(record, cal, titles, inside, existing._1, existing._2))

  /** How long a read of a project's Zoho entries answers without being read again. Entries made in Zoho by hand, the
    * only ones a read is for, are rare; every read counts against Zoho's daily limit on API calls.
    */
  private val ZohoEntriesFreshMs = 5 * 60_000.0

  /** One read of a Zoho project's time entries, over the days `from` to `to`, made at `at`. */
  private final case class EntriesRead(from: String, to: String, at: Double, entries: Future[Vector[ZohoExistingEntry]]):
    def covers(f: String, t: String): Boolean = from <= f && t <= to

  /** The last read of each Zoho project's entries, by project. One read serves every caller whose days fall inside it,
    * whatever thread or session asks; a caller reaching outside it reads again over both spans together.
    */
  private val zohoEntryReads   = mutable.Map.empty[String, EntriesRead]
  /** The projects read again behind an answer already given. */
  private val zohoEntryRereads = mutable.Set.empty[String]

  /** A Zoho project's time entries from one day to another. A read answers at once from the last one that covers the
    * days: within [[ZohoEntriesFreshMs]] as it is, later while Zoho is read again behind it. When that read finds
    * entries made outside this plugin that differ, that is announced as [[Change.ZohoHandEntries]]; entries this plugin
    * made never are, as everything that shows them already knows of them. `fresh` reads Zoho now, whatever was read.
    */
  private def zohoEntries(
    projectId: String,
    from: String,
    to: String,
    fresh: Boolean = false): Future[Vector[ZohoExistingEntry]] =
    def read(f: String, t: String): EntriesRead =
      val r = EntriesRead(f, t, js.Date.now(), zoho.clientOrFail().flatMap(_.timeEntries(f, t, projectId)))
      zohoEntryReads.update(projectId, r)
      r.entries.onComplete {
        case scala.util.Success(es) => store.saveZohoEntryRead(projectId, f, t, r.at, ZohoExistingEntry.encode(es))
        case _                      => if zohoEntryReads.get(projectId).contains(r) then zohoEntryReads -= projectId
      }
      r
    // The last read survives a restart: after one it answers as it would have, and Zoho is read again behind it.
    def stored: Option[EntriesRead] =
      store.zohoEntryRead(projectId).flatMap((f, t, at, text) =>
        ZohoExistingEntry.decode(text).map(es => EntriesRead(f, t, at, Future.successful(es)))
      ).map { r =>
        zohoEntryReads.update(projectId, r)
        r
      }
    def notMine(es: Vector[ZohoExistingEntry]): Set[ZohoExistingEntry] =
      val mine = store.allEntryIds()
      es.filterNot(e => mine(e.timeEntryId)).toSet
    def announceIfDiffers(previous: Vector[ZohoExistingEntry], again: EntriesRead): Unit =
      again.entries.foreach(now =>
        if notMine(now) != notMine(previous) then changes(Change.ZohoHandEntries(projectId))
      )
    val answer = zohoEntryReads.get(projectId).orElse(stored) match
      case Some(r) if fresh                                                           =>
        val previous = r.entries.value.flatMap(_.toOption)
        val again    = read(Ordering[String].min(from, r.from), Ordering[String].max(to, r.to))
        previous.foreach(announceIfDiffers(_, again))
        again
      case Some(r) if r.covers(from, to) && js.Date.now() - r.at < ZohoEntriesFreshMs => r
      // The last read is done: answer with it, and read again behind it.
      case Some(r) if r.covers(from, to) && r.entries.value.exists(_.isSuccess)       =>
        val previous = r.entries.value.get.get
        if zohoEntryRereads.add(projectId) then
          val again = read(r.from, r.to)
          again.entries.onComplete(_ => zohoEntryRereads -= projectId)
          announceIfDiffers(previous, again)
        r
      case Some(r) if r.covers(from, to)                                              => r
      case Some(r)                                                                    =>
        read(Ordering[String].min(from, r.from), Ordering[String].max(to, r.to))
      case None                                                                       => read(from, to)
    answer.entries.map(_.filter(e => from <= e.date && e.date <= to))

  private def handEntered(
    target: Option[ZohoTarget],
    days: Seq[String]): Future[(Vector[HandEntered], Option[String])] =
    (target, days.minOption, days.maxOption) match
      case (Some(t), Some(from), Some(to)) =>
        zohoEntries(t.projectId, from, to).map { entries =>
          val mine = store.allEntryIds()
          (entries.filterNot(e => mine(e.timeEntryId)).filter(e => days.contains(e.date)).map(HandEntered.apply), None)
        }.recover { case e => (Vector.empty, Some(errorMessage(e))) }
      case _                               => Future.successful((Vector.empty, None))

  def setLeftOut(stretch: Span, leftOut: Boolean): Unit =
    store.setLeftOut(stretch, leftOut)
    changes(Change.LeftOut(stretch.threadId))

  def setNotes(root: String, day: String, notes: Option[String]): Unit =
    store.setNotesOverride(root, day, notes)
    changes(Change.NotesEdited(root))

  /** Decides a shared stretch of the thread's ledger. */
  def decide(key: BlockKey, allocation: Allocation, root: String, subthreads: Boolean): Future[Either[String, Unit]] =
    ledger(root, subthreads).map(_.flatMap { l =>
      l.blocks.map(_._1).find(_.key == key) match
        case None        => Left("that stretch is not part of this thread's ledger; reload")
        case Some(block) =>
          for
            valid <- Allocation.validate(allocation, block)
            _     <- decidable()(key, Some(valid))
          yield
            // Pieces decided before the stretch was cut whole are replaced by the decision on the whole.
            Decisions.piecesOf(key, store.decisions().keys).foreach(store.deleteDecision)
            store.saveDecision(key, valid)
            changes(Change.Decided(key))
    })

  /** Takes back the stretch's decision, made on it or on pieces of it (see [[Decisions.resolve]]). */
  def undecide(key: BlockKey): Either[String, Unit] =
    decidable()(key, None).map { _ =>
      (key +: Decisions.piecesOf(key, store.decisions().keys)).foreach(store.deleteDecision)
      changes(Change.Decided(key))
    }

  /** Whether a shared stretch may be decided so (none: left undecided), given what was sent (see
    * [[Decisions.refusing]]); else why not, for the user.
    */
  private def decidable(): (BlockKey, Option[Allocation]) => Either[String, Unit] =
    val sent   = Coverage.of(ledgerOf().covering.filter(_.billed).map(_.span))
    val stored = store.decisions()
    (key, next) =>
      val now     = Decisions.resolve(Seq(OverlapBlock(key.day, key.start, key.end, key.threadIds)), stored).get(key)
      val against = Decisions.refusing(key, now, next, Decisions.sentFor(key, sent))
      Either.cond(
        against.isEmpty,
        (),
        s"time in that shared stretch was already sent for ${against.toVector.sorted.mkString(", ")}; " +
          "undo that submission first to give it to another thread"
      )

  /** The shared stretches of the ledger reaching into `period`, decided or not. */
  private def sharedWithin(l: LedgerResult, period: Option[Period]): Vector[(OverlapBlock, Option[Allocation])] =
    l.blocks.filter((b, _) => period.forall(p => b.end > p.start && b.start < p.end))

  /** The undecided shared stretches of the ledger reaching into `period`. */
  private def undecidedWithin(l: LedgerResult, period: Option[Period]): Vector[OverlapBlock] =
    sharedWithin(l, period).collect { case (b, None) => b }

  /** The ledger of each of `roots` with its subthreads, and its shared stretches reaching into `period`, decided or
    * not. The stretches come from each root's own ledger, so a decision on one is one that ledger accepts.
    */
  def sessionShared(roots: Vector[String], period: Period): Future[Either[String, Vector[(LedgerResult, Vector[SharedBlock])]]] =
    val distinct = roots.distinct
    for
      (cal, _) <- calendar()
      created  <- Future.traverse(distinct)(threadSummary).map(_.map(_.createdAt))
      // One read of the recording as far back as the oldest root's ledger reaches serves every ledger.
      _        <- created.minOption.fold(Future.unit)(oldest =>
                    recordedIntervals(cal.dayStart(oldest - 24 * 3600_000L), cal.nextDayStart(js.Date.now().toLong))
                      .map(_ => ())
                  )
      ledgers  <- Future.traverse(distinct)(root => ledger(root, subthreads = true))
    yield
      val sent = Coverage.of(ledgerOf().covering.filter(_.billed).map(_.span))
      ledgers.foldLeft(Right(Vector.empty): Either[String, Vector[(LedgerResult, Vector[SharedBlock])]]) { (acc, l) =>
        for done <- acc; one <- l
        yield done :+ (one -> sharedWithin(one, Some(period)).map((b, a) =>
          SharedBlock(b, b.threadIds.filter(one.bills), a, Decisions.sentFor(b.key, sent))
        ))
      }

  /** Every undecided shared stretch of the ledger with exactly one client thread goes to that thread: of those reaching
    * into `within`, when given.
    */
  def decideSoleBillable(root: String, subthreads: Boolean, within: Option[Period]): Future[Either[String, Int]] =
    ledger(root, subthreads).map(_.map { l =>
      val allowed   = decidable()
      val decisions = Submissions.soleBillableDecisions(undecidedWithin(l, within), l.bills)
        .filter(d => allowed(d.key, Some(d.allocation)).isRight)
      decisions.foreach { d =>
        Decisions.piecesOf(d.key, store.decisions().keys).foreach(store.deleteDecision)
        store.saveDecision(d.key, d.allocation)
      }
      changes(decisions.map(d => Change.Decided(d.key))*)
      decisions.size
    })

  final case class SubmitOutcome(submission: Submission, entries: Vector[SubmissionEntry]):
    def record(titles: Map[String, String]): SubmissionRecord =
      SubmissionRecord(
        submission.id,
        submission.rootThreadId,
        titles.getOrElse(submission.rootThreadId, submission.rootThreadId),
        submission.spans.map(sp =>
          SubmissionSpan(sp.threadId, titles.getOrElse(sp.threadId, sp.threadId), sp.start, sp.end)
        ),
        submission.sentTo,
        submission.createdAt.toLong,
        entries
      )

  /** Blockers that stop a plan from being sent. */
  def blockers(p: PlanResult): Vector[String] =
    Vector(
      Option.when(p.target.isEmpty)("the thread is not client work; choose where it bills first"),
      Option.when(p.plan.undecided.nonEmpty)(s"${p.plan.undecided.size} shared stretch(es) still need a decision"),
      Option.when(p.entries.isEmpty)("no time to send: every window is left out or nothing was recorded")
    ).flatten

  /** Sends the draft `pick` names (or records it as settled without billing), if it is still what was `confirmed`. The
    * submission records the spans of the stretches it covers.
    */
  def submit(
    root: String,
    subthreads: Boolean,
    pick: DraftPick,
    billed: Boolean,
    confirmed: Confirmed): Future[Either[String, SubmitOutcome]] =
    submitPlan(root, planOf(root, subthreads, pick), billed, confirmed)

  /** The draft `pick` names as the Zoho entries it would go out in, one draft each: its stretches grouped by the piece
    * of work they were, with the notes for each, priced as if sent in turn. A stretch without a line gets one first.
    */
  def prepareEntries(root: String, subthreads: Boolean, pick: DraftPick): Future[Either[String, Vector[PlanResult]]] =
    ledger(root, subthreads).flatMap {
      case Left(e)  => Future.successful(Left(e))
      case Right(l) =>
        draft(l, pick.keysOn(l.stretches.map(_.stretch))).flatMap { whole =>
          if blockers(whole).nonEmpty then Future.successful(Left(blockers(whole).mkString("; ")))
          else
            val windows = whole.lines.map(_.window)
            for
              failures <- summaries.writeLines(whole.lines.filterNot(_.fromModel).map(_.window))
              lines    <- summaries.lines(windows)
              result   <- windows.filterNot(w => lines.contains(w.key)) match
                            case Vector() =>
                              for
                                groups <- summaries.entries(
                                            windows.groupBy(_.day).toVector.sortBy(_._1)
                                              .map((day, own) => day -> own.map(w => w -> WorkedStretch(lines(w.key), billableMs(l, w))))
                                          )
                                plans  <- inTurn(l, groups)
                              yield Right(plans)
                            case without  =>
                              val why = if failures.isEmpty then "" else s": ${failures.mkString("; ")}"
                              Future.successful(Left(s"${without.size} of these stretches could not be summarized$why"))
            yield result
        }
    }

  /** The billable time of one stretch of the ledger: without its shared time that went to other threads. */
  private def billableMs(l: LedgerResult, w: Window): Long =
    Submissions.plan(l.coveredIds, Vector(w), l.recording, store.decisions(), l.bills).totalMs

  /** The drafts of `groups`, each with its notes, priced as if sent one after another. A group with too little time for
    * an entry goes along with another of its day; a day with no billable time at all has no draft.
    */
  private def inTurn(l: LedgerResult, groups: Vector[(Vector[Window], String)]): Future[Vector[PlanResult]] =
    def drafts(of: Vector[(Vector[Window], String)]): Future[Vector[PlanResult]] =
      of.foldLeft(Future.successful(Vector.empty[PlanResult])) { case (prior, (windows, notes)) =>
        for
          done <- prior
          p    <- draft(l, windows.map(_.key).toSet)
        yield done :+ p.copy(entries = p.entries.map(_.copy(notes = notes, notesEdited = false, notesFromModel = true)))
      }
    drafts(groups).flatMap { plans =>
      val proposed = groups.zip(plans).map { case ((windows, notes), p) => ProposedEntry(windows, p.entries.map(_.exactMs).sum, notes) }
      val kept     = ProposedEntry.joinSlivers(proposed).filter(_.exactMs > 0)
      val whole    = if kept == proposed then Future.successful(plans) else drafts(kept.map(e => (e.windows, e.notes)))
      for
        ps        <- whole
        increment <- incrementMinutes()
      yield
        val sent   = l.target.fold(Map.empty[String, SentThatDay])(t => store.sentByDay(t.projectId, t.taskId))
        val billed = ps.zipWithIndex.groupBy((p, _) => p.entries.head.day).flatMap { (day, own) =>
          own.map(_._2).zip(
            ZohoEntries.billedInTurn(own.map(_._1.entries.head.exactMs), sent.getOrElse(day, SentThatDay.nothing), increment)
          )
        }
        ps.zipWithIndex.map { (p, i) =>
          p.copy(entries = p.entries.map(e =>
            e.copy(billedMinutes = billed(i), lessMinutes = math.max(0, ZohoEntries.roundedUp(e.exactMs, increment) - billed(i)))
          ))
        }
    }

  /** What was sent of the entries of one confirmation, in turn, and why the rest was not. */
  final case class SentEntries(outcomes: Vector[SubmitOutcome], failure: Option[String])

  /** Sends each entry as a submission of its own, with the notes confirmed for it, if it still bills the minutes that
    * were confirmed. Stops at the first that cannot be sent; those before it stand.
    */
  def submitEntries(root: String, subthreads: Boolean, entries: Vector[EntryToSend]): Future[Either[String, SentEntries]] =
    val stretches = entries.flatMap(_.stretches)
    val badNotes  = entries.flatMap(_.confirmed.entries.map(_.notes)).exists(n =>
      n.trim.isEmpty || n.trim.length > ZohoEntries.NotesMaxLength
    )
    if stretches.distinct.size != stretches.size then Future.successful(Left("a stretch is in more than one of the entries"))
    else if badNotes then
      Future.successful(Left(s"every entry needs notes of at most ${ZohoEntries.NotesMaxLength} characters"))
    else
      ledger(root, subthreads).flatMap {
        case Left(e)  => Future.successful(Left(e))
        case Right(l) =>
          for
            whole  <- draft(l, stretches.toSet)
            unseen <- if blockers(whole).isEmpty then unseenHandEntries(whole) else Future.successful(None)
            result <- (blockers(whole) ++ unseen).headOption match
                        case Some(why) => Future.successful(Left(why))
                        case None      =>
                          entries.foldLeft(Future.successful(SentEntries(Vector.empty, None))) { (prior, e) =>
                            prior.flatMap { done =>
                              if done.failure.nonEmpty then prior
                              else
                                sendEntry(root, l, e).map {
                                  case Right(o)  => done.copy(outcomes = done.outcomes :+ o)
                                  case Left(why) => done.copy(failure = Some(why))
                                }
                            }
                          }.map(Right(_))
          yield result
      }

  /** Sends one entry of the ledger as it stands, if it still is what was confirmed. */
  private def sendEntry(root: String, l: LedgerResult, e: EntryToSend): Future[Either[String, SubmitOutcome]] =
    draft(l, e.stretches).flatMap { p =>
      val same = p.plan.windows.map(_.key).toSet == e.stretches && p.confirmed.billsLike(e.confirmed)
      p.target.filter(_ => same) match
        case None         =>
          Future.successful(Left("What this would send changed after it was confirmed; it was not sent. Look at it again."))
        case Some(target) =>
          send(root, p.copy(entries = p.entries.zip(e.confirmed.entries).map((own, c) => own.copy(notes = c.notes))), target)
    }

  /** Sends a priced draft as previewed: cached lines or first messages, never a fresh model run. */
  private def submitPlan(
    root: String,
    planned: Future[Either[String, PlanResult]],
    billed: Boolean,
    confirmed: Confirmed): Future[Either[String, SubmitOutcome]] =
    planned.flatMap {
      case Left(error)                                => Future.successful(Left(error))
      case Right(p) if p.confirmed != confirmed       =>
        Future.successful(Left("What this would send changed after it was confirmed; nothing was sent. Look at it again."))
      case Right(p) if p.plan.windows.isEmpty         => Future.successful(Left("no stretch to send or settle"))
      case Right(p) if billed                         =>
        p.target.filter(_ => blockers(p).isEmpty) match
          case None         => Future.successful(Left(blockers(p).mkString("; ")))
          case Some(target) =>
            unseenHandEntries(p).flatMap {
              case Some(why) => Future.successful(Left(why))
              case None      => send(root, p, target)
            }
      case Right(p)                                   =>
        val submission = newSubmission(root, p, sentTo = None)
        store.recordSubmission(submission)
        Future.successful(Right(stands(submission)))
    }

  /** Entries made in Zoho by hand on the plan's days that the plan did not show, read from Zoho now: what was shown may
    * be minutes old (see [[ZohoEntriesFreshMs]]). Some(the reason not to send) when there are any.
    */
  private def unseenHandEntries(p: PlanResult): Future[Option[String]] =
    val days = p.entries.map(_.day)
    (p.target, days.minOption, days.maxOption) match
      case (Some(t), Some(from), Some(to)) =>
        zohoEntries(t.projectId, from, to, fresh = true).map { entries =>
          val mine   = store.allEntryIds()
          val shown  = p.handEntered.map(_.entry.timeEntryId).toSet
          val unseen = entries.filter(e => days.contains(e.date) && !mine(e.timeEntryId) && !shown(e.timeEntryId))
          Option.when(unseen.nonEmpty)(
            s"Zoho has entries on these days made outside bb that the review did not show (" +
              unseen.map(e => s"${e.date} ${e.logTime} ${e.taskName}").mkString(", ") +
              "); nothing was sent. Look at it again before sending."
          )
        }
      case _                               => Future.successful(None)

  private def newSubmission(root: String, p: PlanResult, sentTo: Option[ZohoTarget]): Submission =
    // Several can be made in one millisecond.
    val id = Iterator.from(0).map(i => s"sub-${js.Date.now().toLong + i}-${root.takeRight(6)}")
      .find(store.submission(_).isEmpty).get
    Submission(
      id = id,
      rootThreadId = root,
      spans = p.plan.windows.map(w => Span(w.threadId, w.start, w.end)),
      sentTo = sentTo,
      createdAt = js.Date.now()
    )

  /** What follows from a recorded submission that stands: its stretches are no longer unbilled. */
  private def stands(submission: Submission): SubmitOutcome =
    val root = submission.rootThreadId
    store.clearNotesOverrides(root)
    changes(Change.Submitted(submission.spans.map(_.threadId).toSet + root), Change.NotesEdited(root))
    SubmitOutcome(submission, store.entriesOf(submission.id))

  /** Sends the plan's entries to Zoho, recorded as a submission before the first is asked for. */
  private def send(root: String, p: PlanResult, target: ZohoTarget): Future[Either[String, SubmitOutcome]] =
    val submission = newSubmission(root, p, Some(target))
    val id         = submission.id
    // Zoho failed part way. The submission is withdrawn only when Zoho surely has none of it; otherwise its stretches
    // stay billed, since offering them again could bill the client twice.
    def failed(e: Throwable): Either[String, SubmitOutcome] =
      val sent    = store.entriesOf(id)
      val unsent  = p.entries.map(_.day).filterNot(d => sent.exists(_.day == d))
      val inZoho  = sent.filter(_.timeEntryId.isDefined)
      val already =
        if inZoho.isEmpty then ""
        else s"Sent ${inZoho.map(s => s"${s.day} ${Durations.hoursMinutes(s.minutes * 60_000)}").mkString(", ")} to Zoho. "
      e match
        case _: ZohoRefusal if inZoho.isEmpty =>
          store.deleteSubmission(id)
          Left(s"Nothing was sent: ${errorMessage(e)}")
        case _: ZohoRefusal                 =>
          val _ = stands(submission)
          Left(
            s"${already}Not sent: ${unsent.mkString(", ")}, because ${errorMessage(e)}. All of this time counts as sent: " +
              s"undo submission $id to take it back, or enter the missing days in Zoho by hand."
          )
        case _                              =>
          val _     = stands(submission)
          val later = unsent.drop(1)
          Left(
            s"${already}Zoho may or may not have the entry for ${unsent.take(1).mkString}, because ${errorMessage(e)}. " +
              (if later.isEmpty then "" else s"Not sent: ${later.mkString(", ")}. ") +
              s"So that nothing is billed twice, all of this time counts as sent. Look in Zoho: delete that entry if it is there, then undo submission $id and send again."
          )
    for
      client  <- zoho.clientOrFail()
      userId  <- zoho.userId()
      _        = store.recordSubmission(submission)
      outcome <- p.entries.foldLeft(Future.unit)((before, e) =>
                   before.flatMap { _ =>
                     val notes   = ZohoEntries.notes(e.notes)
                     val logTime = ZohoEntries.logTime(e.billedMinutes)
                     val created =
                       if e.billedMinutes == 0 then Future.successful(None)
                       else
                         client
                           .createTimeEntry(
                             ZohoTimeEntryBody(target.projectId, target.taskId, userId, e.day, logTime, notes)
                           )
                           .map(Some(_))
                     created.map { zohoId =>
                       store.recordEntry(id, SubmissionEntry(e.day, zohoId, e.billedMinutes, notes), e.exactMs)
                       zohoId.foreach(zid =>
                         bb.log.info(
                           s"created Zoho time entry $zid: ${e.day} $logTime ${target.projectName} / ${target.taskName} for thread $root"
                         )
                       )
                     }
                   }
                 ).transform {
                   case Success(_) => Success(Right(stands(submission)))
                   case Failure(e) => Success(failed(e))
                 }
    yield outcome

  /** Deletes a submission: its Zoho entries go, and the stretches it covered are unbilled again. Any submission, in any
    * order, since billed is only ever what the remaining submissions cover.
    */
  def undo(submissionId: String): Future[Either[String, Int]] =
    store.submission(submissionId) match
      case None    => Future.successful(Left(s"no submission $submissionId"))
      case Some(s) =>
        def inZoho    = store.entriesOf(s.id).flatMap(e => e.timeEntryId.map(_ -> e.day))
        val entries   = inZoho
        // One at a time, each forgotten here once Zoho has deleted it: a failure part way leaves the submission with
        // exactly the entries still in Zoho, and undoing it again deletes only those.
        val deletions =
          if entries.isEmpty then Future.unit
          else
            zoho.clientOrFail().flatMap(client =>
              entries.foldLeft(Future.unit) { case (done, (timeEntryId, day)) =>
                done.flatMap(_ => client.deleteTimeEntry(timeEntryId).map(_ => store.deleteEntry(s.id, day)))
              }
            )
        deletions.map { _ =>
          store.deleteSubmission(s.id)
          changes(Change.Submitted(s.spans.map(_.threadId).toSet + s.rootThreadId))
          Right(entries.size)
        }.recover { case e =>
          val left = inZoho
          Left(
            s"Deleted ${entries.size - left.size} of ${entries.size} Zoho entries, then failed: ${errorMessage(e)}. " +
              s"Submission $submissionId still stands for ${left.map(_._2).mkString(", ")}; undo it again to delete those."
          )
        }

  def submissions(threadId: Option[String]): Future[Vector[SubmissionRecord]] = records(store.submissionsOf(threadId))

  final case class ReportLine(
    threadId: String,
    title: String,
    minutes: Long,
    days: Vector[String],
    project: String,
    task: String)
  final case class Report(
    customerId: String,
    customerName: String,
    from: String,
    to: String,
    lines: Vector[ReportLine]):
    def totalMinutes: Long = lines.map(_.minutes).sum
    def markdown: String   =
      val header = s"# $customerName: $from to $to\n\nTotal: ${Durations.hoursMinutes(totalMinutes * 60_000)}\n"
      val rows   = lines.map(l =>
        s"- ${l.title} (${l.project} / ${l.task}): ${Durations.hoursMinutes(l.minutes * 60_000)} on ${l.days.mkString(", ")}"
      )
      (header +: rows).mkString("\n")

  /** What was sent for a customer in a day range, one line per thread under each project and task. */
  def report(customerId: String, from: String, to: String): Future[Report] =
    val rows   = store.entriesBetween(customerId, from, to)
    val groups = rows.groupBy((threadId, target, _) => (threadId, target.projectId, target.taskId)).toVector
    Future
      .traverse(groups) { case ((threadId, _, _), sent) =>
        val entries = sent.map(_._3)
        val target  = sent.head._2
        threadTitle(threadId).map { title =>
          ReportLine(
            threadId,
            title,
            entries.map(_.minutes).sum,
            entries.map(_.day).distinct.sorted,
            target.projectName,
            target.taskName
          )
        }
      }
      .map(lines =>
        Report(
          customerId,
          rows.headOption.map(_._2.customerName).getOrElse(customerId),
          from,
          to,
          lines.sortBy(l => (l.days.headOption, l.title))
        )
      )
