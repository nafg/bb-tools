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
  /** The shared stretches that hold open time of the session's client threads, decided or not. */
  shared: Vector[SharedBlock],
  titles: Map[String, String],
  /** When each submission was made, by its id, for "sent on" and "settled on". */
  submissionStamps: Map[String, Long],
  /** The billing roots whose summaries are being written now. */
  summarizing: Set[String],
  /** The recorded signals of the chosen session's threads that start in it. */
  signals: Vector[activitycore.Signal])

/** A dated Zoho entry a submission would create, or none when it bills no minutes. `before` is what was sent for its
  * day already, and the day's whole time is rounded up once, to a multiple of `incrementMinutes`. `notesFromModel` says
  * the notes are the model's paragraph for the day; otherwise they are the day's stretch lines joined, unless the user
  * edited them (`notesEdited`).
  */
final case class EntryLine(
  day: String,
  exactMs: Long,
  before: SentThatDay,
  incrementMinutes: Int,
  notes: String,
  notesEdited: Boolean,
  notesFromModel: Boolean):
  def billedMinutes: Long = ZohoEntries.billedMinutes(exactMs, before, incrementMinutes)

  /** How many fewer it bills than its own time rounded up, because rounding up earlier sends that day billed them. */
  def lessMinutes: Long = math.max(0, ZohoEntries.roundedUp(exactMs, incrementMinutes) - billedMinutes)

/** A hand-entered Zoho entry on one of the submission's dates that this plugin did not create. */
final case class HandEntered(entry: ZohoExistingEntry)

/** One stretch as every screen shows it: its state, its line, and the conversation during it. */
final case class LedgerLine(stretch: LedgerStretch, summary: String, fromModel: Boolean, messages: Vector[Message]):
  export stretch.window

/** A draft on the ledger of `root` and of the subthreads that bill with it, priced. */
final case class PlanResult(
  root: ThreadAccount,
  covered: Vector[ThreadAccount],
  /** Threads under the root left out because they bill elsewhere or are not client work. */
  leftOut: Vector[(ThreadAccount, String)],
  target: Option[ZohoTarget],
  calendar: IntlCalendar,
  plan: SubmissionPlan,
  lines: Vector[LedgerLine],
  entries: Vector[EntryLine],
  handEntered: Vector[HandEntered],
  handEnteredError: Option[String],
  summariesAvailable: Boolean,
  /** Draftable stretches of the covered threads the draft leaves out: what stays unbilled if this is sent as is. */
  later: Vector[LedgerLine],
  /** Every submission that covers any of the covered threads, newest first, so the panel can say what was sent. */
  history: Vector[SubmissionRecord],
  titles: Map[String, String]):
  /** What sending it agrees to, a Zoho entry for each day it bills, or what stops it from being sent. */
  def toSend: Either[Vector[String], Confirmed] =
    val problems = Vector(
      Option.when(target.isEmpty)("the thread is not client work; choose where it bills first"),
      Option.when(plan.undecided.nonEmpty)(s"${plan.undecided.size} shared stretch(es) still need a decision"),
      Option.when(entries.isEmpty)("no time to send: every window is left out or nothing was recorded")
    ).flatten
    target.filter(_ => problems.isEmpty).toRight(problems).map { t =>
      val spansOf = plan.byDay.map((day, own) => day -> own.spans).toMap
      Confirmed(
        t,
        handEntered.map(_.entry.timeEntryId).toSet,
        entries.map(e => EntryToSend(spansOf(e.day), e.day, e.billedMinutes, e.notes))
      )
    }

  def blockers: Vector[String] = toSend.left.getOrElse(Vector.empty)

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
      }

  /** How long a read of the recording answers narrower reads: a screen reads it for several ledgers at once, and again
    * after each change made on it. Only what was recorded since is missing.
    */
  private val RecordingReuseMs = 60_000.0

  /** A read of the recording: when it began, the range `[from, to)` asked for, and the intervals, clipped to it. */
  private final case class RecordingRead(at: Double, from: Long, to: Long, intervals: Future[Either[String, Vector[Interval]]])
  private var recordingRead: Option[RecordingRead] = None

  /** The recorded intervals from `from` to `to`, clipped to it as the recorder clips them, each thread's latest noted
    * for [[conversationOf]]. A read begun in the last [[RecordingReuseMs]] answers it when it reached as far back and
    * as far on, or on to within a second of when it was made (nothing is recorded after then); `fresh` reads it now.
    */
  private def recording(from: Long, to: Long, fresh: Boolean = false): Future[Either[String, Vector[Interval]]] =
    val now = js.Date.now()
    recordingRead.filter(r => !fresh && now - r.at < RecordingReuseMs && r.from <= from && r.to >= math.min(to, r.at - 1000)) match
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

  /** The recorded intervals from `from` to `to`, without those of deleted threads. */
  private def intervalsOfLiveThreads(from: Long, to: Long): Future[Either[String, Vector[Interval]]] =
    recording(from, to).flatMap {
      case Left(error) => Future.successful(Left(error))
      case Right(all)  =>
        deletedAmong(all.map(_.threadId)).map(deleted => Right(all.filterNot(i => deleted(i.threadId))))
    }

  /** The agent turns the user set going from `from` to `to`, without those of deleted threads. Sessions are cut by them
    * too, so without them there are no sessions to show, only others.
    */
  private def agentSpansOfLiveThreads(from: Long, to: Long): Future[Either[String, Vector[AgentSpan]]] =
    agentSpans(from, to).flatMap {
      case Left(error)  => Future.successful(Left(s"When agents were running could not be read: $error"))
      case Right(spans) =>
        spans.foreach(s => noteActivity(s.threadId, s.end))
        deletedAmong(spans.map(_.threadId)).map(deleted => Right(spans.filterNot(s => deleted(s.threadId))))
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

  /** Everything billing works on, read together: all that was recorded until `at`, and the books of it. Every screen,
    * price and send is worked out from one of these.
    */
  private final case class Reading(
    at: Long,
    calendar: IntlCalendar,
    zoneSource: ZoneSource,
    /** Of the threads that still exist. */
    recording: Vector[Interval],
    context: Context,
    messages: Map[String, Vector[Message]],
    /** The entries made by hand in each Zoho project and task that is billed to, or why they could not be read. */
    inZoho: Map[ZohoTarget, (Vector[HandEntered], Option[String])],
    submissions: Vector[Submission],
    books: Books):
    /** Each of those threads' stretches of recording, as recorded. */
    val windows: Vector[Window] =
      Intervals.splitByDay(recording, calendar).map(i => Window(i.threadId, i.day, i.start, i.end))

    private val recordingOf  = recording.groupBy(_.threadId)
    private val submissionsOf = submissions.flatMap(s => s.spans.map(_.threadId).distinct).groupMapReduce(identity)(_ => 1)(_ + _)

    def billsTo(threadId: String): Option[ZohoTarget] = context.resolution.resolved.get(threadId).flatMap(_.target)

    def titles: Map[String, String] = context.summaries.map((t, sm) => t -> sm.title)

    def account(threadId: String): ThreadAccount =
      val summary = context.summaries.getOrElse(threadId, ThreadSummary(threadId, "", None, 0L, None, deleted = false))
      val own     = recordingOf.getOrElse(threadId, Vector.empty)
      ThreadAccount(
        threadId = threadId,
        title = summary.title,
        projectId = summary.projectId,
        projectName = context.projectNames.getOrElse(summary.projectId, summary.projectId),
        parentThreadId = summary.parentThreadId,
        createdAt = summary.createdAt,
        archivedAt = summary.archivedAt,
        resolved = context.resolution.resolved.getOrElse(threadId, Resolved.Unchosen),
        totals = Ledger.totals(books.stretchesOf(threadId)),
        submissions = submissionsOf.getOrElse(threadId, 0),
        firstActivity = own.map(_.start).minOption,
        lastActivity = own.map(_.end).maxOption
      )

  /** The books last worked out. They follow from their sources alone, so the same sources have the same books. */
  private var lastBooks: Option[Books] = None

  private def booksOf(sources: Books.Sources): Books =
    lastBooks.filter(_.sources == sources).getOrElse {
      val books = Books.of(sources)
      lastBooks = Some(books)
      books
    }

  /** Reads everything recorded until now. `also` are threads it is about whether anything was recorded of them or not.
    * `fresh` waits for the latest of what a screen may show a little late: the recording and the conversations.
    */
  private def reading(also: Vector[String] = Vector.empty, fresh: Boolean = false): Future[Either[String, Reading]] =
    val now = js.Date.now().toLong
    calendar().zip(recording(0L, now, fresh)).flatMap {
      case (_, Left(error))                     => Future.successful(Left(error))
      case ((cal, zoneSource), Right(recorded)) =>
        val everyones = Intervals.splitByDay(recorded, cal)
        val threads   = everyones.map(_.threadId).distinct
        val long      = everyones.filter(i => Windows.mayBeCut(Window(i.threadId, i.day, i.start, i.end))).map(_.threadId).toSet
        for
          deleted <- deletedAmong(threads)
          live     = recorded.filterNot(i => deleted(i.threadId))
          ids      = (threads.filterNot(deleted) ++ also).distinct
          ctx     <- resolveWithContext(ids)
          targets  = ids.flatMap(t => ctx.resolution.resolved.get(t).flatMap(_.target).map(t -> _)).toMap
          // The conversations tell where long stretches are cut, and what the thread itself put in Zoho.
          msgs    <- Future.traverse(ids.filter(t => targets.contains(t) || long(t)))(t =>
                       (if fresh then conversationOf(t) else conversationSoFar(t)).map(t -> _)
                     ).map(_.toMap)
          raw      = targets.keys.map(t => t -> ZohoTrace.of(msgs(t).flatMap(_.call))).toMap
          days     = everyones.map(_.day).distinct ++
                       raw.values.flatten.collect { case ZohoTrace.TimerLeftRunning(s, _) => cal.dayOf(s) }
          inZoho  <- Future.traverse(targets.values.toVector.distinct)(z => handEntered(z, days.distinct).map(z -> _)).map(_.toMap)
        yield
          val submissions = store.submissionsOf(None)
          Right(Reading(
            now,
            cal,
            zoneSource,
            live,
            ctx,
            msgs,
            inZoho,
            submissions,
            booksOf(Books.Sources(
              everyones,
              deleted,
              msgs.map((t, said) => t -> said.filter(_.speaker == Speaker.User).map(_.at)),
              submissions.flatMap(s => s.spans.map(CoveredBy(s.id, billed = s.sentTo.isDefined, _))),
              Coverage.of(store.leftOut()),
              store.divisions(),
              traces = raw.map((t, own) => t -> timerTraces(own, inZoho(targets(t))._1, live.filter(_.threadId == t), cal)),
              bills = targets.keySet
            ))
          ))
    }

  /** A thread's Zoho timer runs, one it left running measured by the time Zoho logged for its entry: logged time, not
    * clock time, since it may have paused. That entry is dated the day the timer started.
    */
  private def timerTraces(raw: Vector[ZohoTrace], byHand: Vector[HandEntered], recorded: Vector[Interval], cal: IntlCalendar): Vector[ZohoTrace] =
    ZohoTrace.lengthened(
      raw,
      left =>
        byHand.map(_.entry).find(e =>
          e.date == cal.dayOf(left.start) && e.notes.trim.nonEmpty && left.detail.contains(e.notes.trim)
        ).map(_.minutes * 60_000L),
      recorded.map(i => (i.start, i.end)),
      cal.nextDayStart
    )

  /** Everything worked and not paid for, from recorded time to unpaid invoice. Zoho is read afresh. */
  def outstanding(): Future[Either[String, Outstanding]] =
    val open = zoho.clientOrFail().flatMap(_.open()).map(Right(_)).recover { case e => Left(errorMessage(e)) }
    val past = byClient(store.submissionsOf(None))
    for read <- reading(); inZoho <- open; submitted <- past yield read.map { r =>
      val unbilled       = r.books.stretches.filter(_.state == StretchState.Unbilled).groupBy(_.window.threadId)
      val ancestry       = r.context.resolution.ancestry.withDefaultValue(Vector.empty)
      val (client, rest) = unbilled.toVector.partition((t, _) => r.billsTo(t).isDefined)
      def isUnchosen(t: String) =
        r.context.resolution.resolved.getOrElse(t, Resolved.Unchosen) == Resolved.Unchosen && !r.context.summaries.get(t).exists(_.deleted)
      Outstanding(
        today = r.calendar.dayOf(r.at),
        timeZone = r.calendar.timeZone,
        unchosen = rest.filter((t, _) => isUnchosen(t))
          .groupMap((t, _) => ancestry(t).filter(isUnchosen).lastOption.getOrElse(t))(identity).toVector
          .map { (top, threads) =>
            val stretches = threads.flatMap(_._2)
            // A stretch shared with a client thread waits for that client's decision, and is counted there.
            val shared    = r.books.sharedWith(stretches).filter(b => b.undecidedMs > 0 && b.billable.isEmpty)
            val since     = stretches.map(_.window.start).min
            UnchosenThread(
              r.account(top),
              under = threads.count(_._1 != top),
              ownMs = stretches.map(_.ownMs).sum,
              shared = shared.map(b => b.key -> b.undecidedMs).toMap,
              since = Moment(since, r.calendar.dayOf(since))
            )
          }.filter(_.ms > 0).sortBy(-_.ms),
        unsent = client.groupMap { (t, _) =>
          val to = r.billsTo(t).get
          ZohoPlace(Client(to.customerId, to.customerName), to.projectName, inZoho.toOption.map(_.terms(to.projectId, to.taskId)))
        }(_._2).toVector.map((place, stretches) =>
          place -> Unsent.of(
            r.books,
            stretches.flatten.sortBy(l => (l.window.start, l.window.threadId)),
            t =>
              val root = Mapping.billingRoot(t, ancestry(t), r.billsTo)
              (root, r.titles.getOrElse(root, root))
          )
        ).filterNot(_._2.isEmpty),
        zoho = inZoho.map(_.open),
        past = submitted.map(_._2).toSet
      )
    }

  /** Each submission with the client it is for: the one it was sent to, or the one that the thread of a settled one bills
    * to now. None when that thread bills to nobody.
    */
  private def byClient(subs: Vector[Submission]): Future[Vector[(Submission, Option[Client])]] =
    resolveWithContext(subs.filter(_.sentTo.isEmpty).map(_.rootThreadId).distinct).map { ctx =>
      subs.map(s =>
        s -> s.sentTo.orElse(ctx.resolution.resolved.get(s.rootThreadId).flatMap(_.target)).map(t => Client(t.customerId, t.customerName))
      )
    }

  /** What was sent or settled with work on the days from `from` to `to`, for a client, or in threads that bill to nobody. */
  def history(clientId: Option[String], from: Option[CivilDate], to: Option[CivilDate]): Future[History] =
    for
      submitted <- byClient(store.submissionsOf(None))
      its        = submitted.filter(_._2.map(_.id) == clientId)
      all       <- records(its.map(_._1))
      (cal, _)  <- calendar()
    yield History.of(
      its.flatMap(_._2).headOption.map(_.name).orElse(clientId).getOrElse("Not for a client"),
      all,
      from,
      to,
      cal,
      cal.timeZone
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
    reading().map(_.map { r =>
      val recent = r.recording.filter(_.end > since).map(_.threadId).distinct
      Overview(
        since = since,
        now = r.at,
        calendar = r.calendar,
        zoneSource = r.zoneSource,
        threads = (recent ++ recent.flatMap(r.context.resolution.ancestry.getOrElse(_, Vector.empty))).distinct.map(r.account),
        projectRules = r.context.projectRules,
        warnings = r.context.resolution.warnings
      )
    })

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
    reading().zip(agentSpansOfLiveThreads(0L, js.Date.now().toLong)).flatMap {
      case (Left(error), _)              => Future.successful(Left(error))
      case (_, Left(error))              => Future.successful(Left(error))
      case (Right(r), Right(agentSpans)) =>
        val sessions   = Sessions.of(r.windows, agentSpans)
        val unbilledMs = r.books.stretches
          .filter(l => l.state == StretchState.Unbilled && r.billsTo(l.window.threadId).isDefined)
          .flatMap(l => Sessions.containing(sessions, l.window).map(_.start -> l.keptMs))
          .groupMapReduce(_._1)(_._2)(_ + _)
        // The session to open: the one asked for, else the oldest with something left to bill, else the latest.
        val chosen     = sessions.find(s => at.exists(a => s.start <= a && a <= s.end))
          .orElse(sessions.find(s => unbilledMs.getOrElse(s.start, 0L) > 0))
          .orElse(sessions.lastOption)
        chosen match
          case None    =>
            Future.successful(Right(SessionScreenResult(
              r.at, r.calendar, sessions, unbilledMs, None, Vector.empty, Vector.empty, Vector.empty, Map.empty, Map.empty, summarizing, Vector.empty
            )))
          case Some(s) =>
            val stretches = r.books.stretches.filter(l => Sessions.containing(sessions, l.window).contains(s))
            val ids       = stretches.map(_.window.threadId).distinct
            // The user decides who gets shared time by them.
            val signals   = recorder.signals(s.start, s.end)
            for
              // Those of threads that do not bill are read for this session only.
              others <- Future.traverse(ids.filterNot(r.messages.contains))(t => conversationOf(t, s.end).map(t -> _))
              lines  <- linesOf(r, r.messages ++ others, stretches)
              sigs   <- signals
            yield sigs.left.map(e => s"What shows where you were could not be read: $e").map(all => SessionScreenResult(
              r.at,
              r.calendar,
              sessions,
              unbilledMs,
              Some(s),
              (ids ++ ids.flatMap(r.context.resolution.ancestry.getOrElse(_, Vector.empty))).distinct.map(r.account),
              lines,
              r.books.sharedWith(stretches.filter(l => r.billsTo(l.window.threadId).isDefined && open(l))).filter(_.billable.nonEmpty),
              r.titles,
              r.submissions.map(sub => sub.id -> sub.createdAt.toLong).toMap,
              summarizing,
              all.filter(g => ids.contains(g.threadId) && g.start >= s.start && g.start <= s.end)
            ))
    }

  /** Whether some of the stretch is still to bill, or was given to another thread and could be taken back. */
  private def open(l: LedgerStretch): Boolean =
    l.state match
      case StretchState.GivenAway(_) => true
      case state                     => state.draftable

  /** The stretches with their lines, and what was said in each. */
  private def linesOf(r: Reading, messages: Map[String, Vector[Message]], stretches: Vector[LedgerStretch]): Future[Vector[LedgerLine]] =
    summaries.lines(stretches.map(_.window)).map { described =>
      stretches.map { l =>
        val w      = l.window
        val inside = messages.getOrElse(w.threadId, Vector.empty).filter(m => m.at >= w.start && m.at < w.end)
        LedgerLine(
          l,
          described.getOrElse(w.key, summaries.fallbackWindow(r.titles.getOrElse(w.threadId, w.threadId), inside)),
          described.contains(w.key),
          inside
        )
      }
    }

  /** The threads whose time goes out with `root`'s: it, and those under it that bill to the same place. None when it is
    * not client work.
    */
  private def coveredBy(r: Reading, root: String, subthreads: Boolean): Vector[String] =
    r.billsTo(root).fold(Vector.empty)(target => family(r, root, subthreads).filter(r.billsTo(_).contains(target)))

  /** `root` and, with `subthreads`, every recorded thread under it. */
  private def family(r: Reading, root: String, subthreads: Boolean): Vector[String] =
    root +: (if subthreads then r.context.resolution.ancestry.collect { case (t, above) if above.contains(root) => t }.toVector.sorted else Vector.empty)

  /** What `pick` picks of the ledger of `root`. */
  private def picked(r: Reading, root: String, subthreads: Boolean, pick: DraftPick): Vector[LedgerStretch] =
    pick.of(coveredBy(r, root, subthreads).flatMap(r.books.stretchesOf).sortBy(l => (l.window.start, l.window.threadId)))

  /** The shared stretches that stop the unbilled time of `root`, and of the threads under it that bill with it, from
    * being sent until they are decided.
    */
  def sharedToDecide(root: String): Future[Either[String, Vector[SharedBlock]]] =
    reading(Vector(root)).map(_.map(r => r.books.plan(picked(r, root, subthreads = true, DraftPick.AllUnbilled)).undecided))

  /** Writes the missing lines of the draft `pick` names on the ledger, and the notes of its days. */
  def summarize(root: String, subthreads: Boolean, pick: DraftPick): Future[Either[String, Unit]] =
    reading(Vector(root)).flatMap {
      case Left(e)  => Future.successful(Left(e))
      case Right(r) =>
        val plan = r.books.plan(picked(r, root, subthreads, pick))
        summaries.describe(plan.windows, plan.byDay.map((day, own) => summaries.DayToNote(day, own.windows)))
          .map(Right(_))
          .recover { case e => Left(errorMessage(e)) }
          .map { result =>
            // A failed run may have written some of the lines.
            changes(Change.Summarized(plan.windows.map(_.threadId).toSet + root))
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
      def orFail[A](read: Either[String, A]) = read.fold(m => throw new RuntimeException(m), identity)
      val windows = orFail(recorded).map(i => Window(i.threadId, "", i.start, i.end))
      val closed  = Sessions.of(windows, orFail(spans)).filter(s => s.start > doneThrough && now - s.end >= Sessions.DefaultGapMs)
      closed.foldLeft(Future.unit) { (prior, session) =>
        for
          _      <- prior
          screen <- sessionScreen(Some(session.start)).map(orFail)
          bills   = screen.threads.filter(_.billsTo.isDefined).map(_.threadId).toSet
          lacking = screen.stretches.filter(l => l.stretch.state == StretchState.Unbilled && !l.fromModel)
                      .map(_.window).filter(w => bills(w.threadId))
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

  /** The draft of `stretches` of the ledger of `root`, priced: the entry of each day with its notes, and what is left for
    * later.
    */
  private def draft(r: Reading, root: String, subthreads: Boolean, stretches: Vector[LedgerStretch]): Future[PlanResult] =
    val target     = r.billsTo(root)
    val covered    = coveredBy(r, root, subthreads)
    val plan       = r.books.plan(stretches)
    val taken      = plan.stretches.map(_.id).toSet
    val byHand     = target.flatMap(r.inZoho.get).getOrElse((Vector.empty, None))
    val history    = r.submissions.filter(s => s.spans.exists(sp => covered.contains(sp.threadId)) || covered.contains(s.rootThreadId))
    for
      increment <- incrementMinutes()
      lines     <- linesOf(r, r.messages, plan.stretches)
      later     <- linesOf(r, r.messages, covered.flatMap(r.books.stretchesOf).filter(l => l.state.draftable && !taken(l.id)))
      available <- summaries.available()
      past      <- records(history)
    yield
      val edited  = store.notesOverrides(root)
      val sent    = target.fold(Map.empty[String, SentThatDay])(t => store.sentByDay(t.projectId, t.taskId))
      val entries = plan.byDay.map { (day, own) =>
        val dayLines = lines.filter(_.window.day == day)
        // The model's paragraph for exactly these lines, else the lines joined.
        val written  = Option.when(dayLines.forall(_.fromModel))(summaries.notes(day, dayLines.map(l => l.window -> l.summary))).flatten
        EntryLine(
          day,
          own.totalMs,
          sent.getOrElse(day, SentThatDay.nothing),
          increment,
          ZohoEntries.notes(edited.get(day).orElse(written).getOrElse(ZohoEntries.joinLines(dayLines.map(_.summary).distinct))),
          notesEdited = edited.contains(day),
          notesFromModel = !edited.contains(day) && written.isDefined
        )
      }
      PlanResult(
        root = r.account(root),
        covered = covered.map(r.account),
        leftOut = family(r, root, subthreads).filterNot(covered.contains).filterNot(_ == root).map(t =>
          r.account(t) -> (r.context.resolution.resolved.getOrElse(t, Resolved.Unchosen) match
            case to: Resolved.Billable => s"bills to ${Words.billsTo(to)}"
            case other                 => Words.billsTo(other)
          )
        ),
        target = target,
        calendar = r.calendar,
        plan = plan,
        lines = lines,
        entries = entries,
        handEntered = byHand._1.filter(h => entries.exists(_.day == h.entry.date)),
        handEnteredError = byHand._2,
        summariesAvailable = available,
        later = later,
        history = past,
        titles = r.titles
      )

  /** The priced draft `pick` names on the thread's ledger. */
  def planOf(root: String, subthreads: Boolean, pick: DraftPick): Future[Either[String, PlanResult]] =
    reading(Vector(root), fresh = true).flatMap {
      case Left(e)  => Future.successful(Left(e))
      case Right(r) => draft(r, root, subthreads, picked(r, root, subthreads, pick)).map(Right(_))
    }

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

  /** The entries of the target's Zoho project on `days` that this plugin did not make, or why they could not be read. */
  private def handEntered(target: ZohoTarget, days: Vector[String]): Future[(Vector[HandEntered], Option[String])] =
    days.minOption.zip(days.maxOption).fold(Future.successful((Vector.empty, None)))((from, to) =>
      zohoEntries(target.projectId, from, to).map { entries =>
        val mine = store.allEntryIds()
        (entries.filterNot(e => mine(e.timeEntryId)).filter(e => days.contains(e.date)).map(HandEntered.apply), None)
      }.recover { case e => (Vector.empty, Some(errorMessage(e))) }
    )

  def setLeftOut(time: Vector[Span], leftOut: Boolean): Unit =
    store.setLeftOut(time, leftOut)
    changes(time.map(_.threadId).distinct.map(Change.LeftOut(_))*)

  def setNotes(root: String, day: String, notes: Option[String]): Unit =
    store.setNotesOverride(root, day, notes)
    changes(Change.NotesEdited(root))

  /** Stores the decisions, all of them or, when one may not be made, none. */
  def decide(decisions: Vector[Decision]): Future[Either[String, Unit]] =
    reading().map(_.flatMap { r =>
      decisions.map(r.books.divide).foldLeft(Right(Vector.empty): Either[String, Vector[Division]])((done, d) =>
        for before <- done; one <- d yield before :+ one
      ).map { valid =>
        store.saveDivisions(valid)
        changes(valid.map(d => Change.Decided(d.key))*)
      }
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

  /** Marks the time done without billing it, for the threads of `root`. */
  def settle(root: String, time: Vector[Span]): Future[Either[String, SubmitOutcome]] =
    reading(Vector(root), fresh = true).map(_.flatMap { r =>
      val covered = coveredBy(r, root, subthreads = true)
      val open    = r.books.stretches.filter(_.state.draftable)
      def isOpen(s: Span) = open.exists(l => l.window.threadId == s.threadId && l.window.start < s.end && l.window.end > s.start)
      Either.cond(
        time.forall(s => covered.contains(s.threadId) && isOpen(s)),
        stands(newSubmission(root, time, sentTo = None), day = None),
        "some of that time is no longer open; nothing was settled. Look at it again."
      )
    })

  /** The draft `pick` names as the Zoho entries it would go out in, one draft each: its stretches grouped by the piece
    * of work they were, with the notes for each, priced on its own. A stretch without a line gets one first.
    */
  def prepareEntries(root: String, subthreads: Boolean, pick: DraftPick): Future[Either[String, Vector[PlanResult]]] =
    reading(Vector(root), fresh = true).flatMap {
      case Left(e)  => Future.successful(Left(e))
      case Right(r) =>
        draft(r, root, subthreads, picked(r, root, subthreads, pick)).flatMap { whole =>
          if whole.blockers.nonEmpty then Future.successful(Left(whole.blockers.mkString("; ")))
          else
            val stretches = whole.plan.stretches
            for
              failures <- summaries.writeLines(whole.lines.filterNot(_.fromModel).map(_.window))
              lines    <- summaries.lines(stretches.map(_.window))
              result   <- stretches.count(l => !lines.contains(l.key)) match
                            case 0       =>
                              for
                                groups <- summaries.entries(
                                            whole.plan.byDay.map((day, own) =>
                                              day -> own.stretches.map(l => l.window -> WorkedStretch(lines(l.key), l.ownMs))
                                            )
                                          )
                                plans  <- draftsOf(r, root, subthreads, stretches, groups)
                              yield Right(plans)
                            case without =>
                              val why = if failures.isEmpty then "" else s": ${failures.mkString("; ")}"
                              Future.successful(Left(s"$without of these stretches could not be summarized$why"))
            yield result
        }
    }

  /** The drafts of `groups` of `stretches`, each with its notes and priced on its own. A group with too little time for
    * an entry goes along with another of its day; one with no billable time at all has no draft.
    */
  private def draftsOf(
    r: Reading,
    root: String,
    subthreads: Boolean,
    stretches: Vector[LedgerStretch],
    groups: Vector[(Vector[Window], String)]): Future[Vector[PlanResult]] =
    val byKey    = stretches.map(l => l.key -> l).toMap
    val proposed = groups.map((windows, notes) => ProposedEntry(windows, windows.map(w => byKey(w.key).ownMs).sum, notes))
    ProposedEntry.joinSlivers(proposed).filter(_.exactMs > 0).foldLeft(Future.successful(Vector.empty[PlanResult])) { (prior, e) =>
      for
        done <- prior
        p    <- draft(r, root, subthreads, e.windows.map(w => byKey(w.key)))
      yield done :+ p.copy(entries = p.entries.map(_.copy(notes = e.notes, notesEdited = false, notesFromModel = true)))
    }

  /** What was sent of the entries of one confirmation, in turn, and why the rest was not. */
  final case class SentEntries(outcomes: Vector[SubmitOutcome], failure: Option[String])

  private val ChangedSince = "What this would send changed after it was confirmed; it was not sent. Look at it again."

  /** Sends each entry as a submission of its own: exactly the time and the notes confirmed for it, if that time can still
    * be billed and still comes to the minutes confirmed. Stops at the first that cannot be sent; those before it stand,
    * and nothing says the rest was sent.
    */
  def submitEntries(root: String, confirmed: Confirmed): Future[Either[String, SentEntries]] =
    val entries  = confirmed.entries
    val badNotes = entries.exists(e => e.notes.trim.isEmpty || e.notes.trim.length > ZohoEntries.NotesMaxLength)
    if badNotes then
      Future.successful(Left(s"every entry needs notes of at most ${ZohoEntries.NotesMaxLength} characters"))
    else
      reading(Vector(root), fresh = true).flatMap {
        case Left(e)  => Future.successful(Left(e))
        case Right(r) =>
          val spans   = entries.flatMap(_.spans)
          val current = r.books.mayBill(spans) && spans.forall(s => r.billsTo(s.threadId).contains(confirmed.target)) &&
            entries.forall(e => e.spans.nonEmpty && e.spans.forall(s => r.calendar.dayOf(s.start) == e.day && r.calendar.dayOf(s.end - 1) == e.day))
          if !current then Future.successful(Left(ChangedSince))
          else
            unseenHandEntries(confirmed).zip(incrementMinutes()).flatMap {
              case (Some(why), _)    => Future.successful(Left(why))
              case (None, increment) =>
                for
                  client <- zoho.clientOrFail()
                  userId <- zoho.userId()
                  sent   <- entries.foldLeft(Future.successful(SentEntries(Vector.empty, None))) { (prior, e) =>
                              prior.flatMap { done =>
                                if done.failure.nonEmpty then prior
                                else
                                  sendEntry(client, userId, root, confirmed.target, e, increment).map {
                                    case Right(o)  => done.copy(outcomes = done.outcomes :+ o)
                                    case Left(why) => done.copy(failure = Some(why))
                                  }
                              }
                            }
                yield Right(sent)
            }
      }

  /** Entries made in Zoho by hand on the days to send that the user was not shown, read from Zoho now: what they were
    * shown may be minutes old (see [[ZohoEntriesFreshMs]]). Some(the reason not to send) when there are any.
    */
  private def unseenHandEntries(confirmed: Confirmed): Future[Option[String]] =
    val days = confirmed.entries.map(_.day)
    zohoEntries(confirmed.target.projectId, days.min, days.max, fresh = true).map { entries =>
      val mine   = store.allEntryIds()
      val unseen = entries.filter(e => days.contains(e.date) && !mine(e.timeEntryId) && !confirmed.seenInZoho(e.timeEntryId))
      Option.when(unseen.nonEmpty)(
        s"Zoho has entries on these days made outside bb that the review did not show (" +
          unseen.map(e => s"${e.date} ${e.logTime} ${e.taskName}").mkString(", ") +
          "); nothing was sent. Look at it again before sending."
      )
    }

  private def newSubmission(root: String, spans: Vector[Span], sentTo: Option[ZohoTarget]): Submission =
    // Several can be made in one millisecond.
    val id = Iterator.from(0).map(i => s"sub-${js.Date.now().toLong + i}-${root.takeRight(6)}")
      .find(store.submission(_).isEmpty).get
    val submission = Submission(id, root, spans, sentTo, createdAt = js.Date.now())
    store.recordSubmission(submission)
    submission

  /** What follows from a recorded submission that stands: its time is no longer unbilled, and notes written for its day
    * were for it.
    */
  private def stands(submission: Submission, day: Option[String]): SubmitOutcome =
    val root = submission.rootThreadId
    day.foreach(store.setNotesOverride(root, _, None))
    changes(Change.Submitted(submission.spans.map(_.threadId).toSet + root) +: day.map(_ => Change.NotesEdited(root)).toVector*)
    SubmitOutcome(submission, store.entriesOf(submission.id))

  /** Sends one entry, recorded as a submission before Zoho is asked for it. It never fails: what went wrong is said, as
    * the entries before it were sent.
    */
  private def sendEntry(
    client: ZohoClient,
    userId: String,
    root: String,
    target: ZohoTarget,
    entry: EntryToSend,
    increment: Int): Future[Either[String, SubmitOutcome]] =
    val before = store.sentByDay(target.projectId, target.taskId).getOrElse(entry.day, SentThatDay.nothing)
    if ZohoEntries.billedMinutes(entry.exactMs, before, increment) != entry.billedMinutes then Future.successful(Left(ChangedSince))
    else
      val submission = newSubmission(root, entry.spans, Some(target))
      val notes      = ZohoEntries.notes(entry.notes)
      val logTime    = ZohoEntries.logTime(entry.billedMinutes)
      val created    =
        if entry.billedMinutes == 0 then Future.successful(None)
        else client.createTimeEntry(ZohoTimeEntryBody(target.projectId, target.taskId, userId, entry.day, logTime, notes)).map(Some(_))
      created.transform {
        case Success(zohoId)               =>
          store.recordEntry(submission.id, SubmissionEntry(entry.day, zohoId, entry.billedMinutes, notes), entry.exactMs)
          zohoId.foreach(id =>
            bb.log.info(
              s"created Zoho time entry $id: ${entry.day} $logTime ${target.projectName} / ${target.taskName} for thread $root"
            )
          )
          Success(Right(stands(submission, Some(entry.day))))
        case Failure(refusal: ZohoRefusal) =>
          store.deleteSubmission(submission.id)
          Success(Left(s"Zoho refused the entry of ${entry.day}, and it was not sent: ${errorMessage(refusal)}"))
        // Zoho may have it, and offering its time again could bill the client twice.
        case Failure(problem)              =>
          val _ = stands(submission, day = None)
          Success(Left(
            s"Zoho may or may not have the entry of ${entry.day}, because ${errorMessage(problem)}. " +
              "So that nothing is billed twice, its time counts as sent. " +
              s"Look in Zoho: delete that entry if it is there, then undo submission ${submission.id} and send again."
          ))
      }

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
