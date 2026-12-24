package billingcore

/** What a reply is about; the page says how it reads each one. */
object Reply:
  sealed trait Ok
  sealed trait Overview
  sealed trait Plan

  /** The drafts a set of stretches would be sent as, one Zoho entry each. */
  sealed trait Entries

  /** What was sent of a set of entries, and why the rest was not. */
  sealed trait Sent
  sealed trait Submission
  sealed trait Deleted
  sealed trait Submissions
  sealed trait Catalog
  sealed trait Mapping
  sealed trait ProjectMappings
  sealed trait History
  sealed trait Outstanding
  sealed trait Audit
  sealed trait SessionScreen
  sealed trait SharedToDecide

/** Everything the page can ask the plugin: one case per method, carrying exactly the input that method needs. The wire
  * form is `(method, input)`; `encode` and `decode` are the only two places that know its field names.
  */
enum BillingRpc[Reply]:
  /** The threads with recorded time since `since`, with where each bills and what is unbilled. */
  case Overview(since: Long) extends BillingRpc[Reply.Overview]

  /** Every recorded session, and one of them whole: every thread's stretches in it, and its shared stretches. It is the
    * session holding `at`, else the oldest with time to bill.
    */
  case SessionScreen(at: Option[Long]) extends BillingRpc[Reply.SessionScreen]

  /** The shared stretches that stop the thread's unbilled time, and that of the threads under it that bill with it, from
    * being sent until they are decided.
    */
  case SharedToDecide(threadId: String) extends BillingRpc[Reply.SharedToDecide]

  /** Prices the draft: the entries with their notes, and what stops a send. */
  case Draft(threadId: String, subthreads: Boolean, pick: DraftPick) extends BillingRpc[Reply.Plan]

  /** One model run that writes the draft's missing lines and its days' notes. The page's request answers at once and
    * `BillingEvent.SummariesWritten` or `SummariesFailed` says when the run ended; the CLI and the agent wait for it.
    */
  case Summarize(threadId: String, subthreads: Boolean, pick: DraftPick) extends BillingRpc[Reply.Ok]

  /** Strikes time out of every draft, or puts it back. */
  case SetExcluded(time: Vector[Span], excluded: Boolean) extends BillingRpc[Reply.Ok]

  /** The user's own notes for a day's entry; `None` returns to the generated notes. */
  case SetNotes(threadId: String, day: CivilDate, notes: Option[String]) extends BillingRpc[Reply.Ok]

  /** Says who gets each of these shared stretches, or that it is open again: all of them, or none when one is refused. */
  case Decide(decisions: Vector[Decision]) extends BillingRpc[Reply.Ok]

  /** Marks this time of the thread, and of those that bill with it, done without billing it. */
  case Settle(threadId: String, time: Vector[Span]) extends BillingRpc[Reply.Submission]

  /** The draft's stretches grouped into Zoho entries, one per piece of work, each with its notes and what
    * was sent for its day before, so that they can be priced in the order they will go out. A model does the grouping,
    * so the reply takes some seconds; nothing is sent or changed.
    */
  case PrepareEntries(threadId: String, subthreads: Boolean, pick: DraftPick) extends BillingRpc[Reply.Entries]

  /** Sends entries to Zoho in turn, each as a submission of its own with exactly the notes confirmed: one that would
    * bill other minutes than were confirmed is refused, and the ones after a failure are not sent. The one way to send.
    */
  case SubmitEntries(threadId: String, confirmed: Confirmed) extends BillingRpc[Reply.Sent]

  /** Deletes a submission's Zoho entries and returns its stretches to unbilled. */
  case Undo(submissionId: String) extends BillingRpc[Reply.Deleted]

  /** Whether a past submission billed time that was already in Zoho. */
  case Audit(submissionId: String) extends BillingRpc[Reply.Audit]

  case Submissions extends BillingRpc[Reply.Submissions]

  /** Zoho's customers, projects and tasks, from the cache unless `refresh`. */
  case Catalog(refresh: Boolean) extends BillingRpc[Reply.Catalog]

  /** Where a thread's time bills and which rule decides it. */
  case Mapping(threadId: String) extends BillingRpc[Reply.Mapping]

  case Assign(threadId: String, projectId: String, taskId: String)     extends BillingRpc[Reply.Ok]
  case MarkUnbillable(threadId: String)                                extends BillingRpc[Reply.Ok]
  case ClearMapping(threadId: String)                                  extends BillingRpc[Reply.Ok]
  case ProjectMappings                                                 extends BillingRpc[Reply.ProjectMappings]
  case SetProjectMapping(projectId: String, zoho: Vector[ProjectZoho]) extends BillingRpc[Reply.Ok]
  case SetProjectNotClientWork(projectId: String, notClientWork: Boolean) extends BillingRpc[Reply.Ok]

  /** What was sent to Zoho or settled before with work on the days from `from` to `to` (none: no limit), for the client
    * with this id. No client: what was settled in threads that bill to nobody.
    */
  case History(clientId: Option[String], from: Option[CivilDate], to: Option[CivilDate]) extends BillingRpc[Reply.History]

  /** What is worked and not paid for, per client, from recorded time to unpaid invoice. */
  case Outstanding extends BillingRpc[Reply.Outstanding]

  /** Whether it changes which time is billed, to whom, or what has been sent. Summarize and SetNotes change only the
    * words on an entry.
    */
  def changesWhatIsBilled: Boolean =
    this match
      case SetExcluded(_, _) | Decide(_) | Settle(_, _) |
          SubmitEntries(_, _) | Undo(_) | Assign(_, _, _) | MarkUnbillable(_) | ClearMapping(_) |
          SetProjectMapping(_, _) | SetProjectNotClientWork(_, _) => true
      case Overview(_) | SessionScreen(_) | SharedToDecide(_) | Draft(_, _, _) | Summarize(_, _, _) |
          SetNotes(_, _, _) | PrepareEntries(_, _, _) | Audit(_) | Submissions | Catalog(_) | Mapping(_) |
          ProjectMappings | History(_, _, _) | Outstanding => false

  /** The method name on the wire. */
  def method: String =
    val name = productPrefix
    name.head.toLower +: name.tail

  /** The input on the wire. */
  def encode: Wire.Obj =
    import Wire.{Bool, Num, Str}
    this match
      case Overview(since)                   => Wire.obj("since" -> Num(since.toDouble))
      case SessionScreen(at)                 => Wire.obj("at" -> Wire.opt(at.map(a => Num(a.toDouble))))
      case SharedToDecide(threadId)          => Wire.obj("threadId" -> Str(threadId))
      case Draft(threadId, subthreads, pick) =>
        Wire.obj("threadId" -> Str(threadId), "subthreads" -> Bool(subthreads), "pick" -> pick.encode)
      case Summarize(threadId, subthreads, pick) =>
        Wire.obj("threadId" -> Str(threadId), "subthreads" -> Bool(subthreads), "pick" -> pick.encode)
      case SetExcluded(time, excluded)      =>
        Wire.obj("windowKeys" -> Wire.strings(time.map(_.key)), "excluded" -> Bool(excluded))
      case SetNotes(threadId, day, notes)   =>
        Wire.obj("threadId" -> Str(threadId), "day" -> Str(day.iso), "notes" -> Wire.opt(notes.map(Str.apply)))
      case Decide(decisions)                             =>
        Wire.obj("decisions" -> Wire.Arr(decisions.map(d =>
          Wire.obj(
            "key"        -> Str(d.key.text),
            "allocation" -> Wire.opt(d.allocation.map(_.encode)),
            "seen"       -> Wire.opt(d.seen.map(_.encode))
          )
        )))
      case Settle(threadId, time)                        =>
        Wire.obj("threadId" -> Str(threadId), "windowKeys" -> Wire.strings(time.map(_.key)))
      case PrepareEntries(threadId, subthreads, pick)    =>
        Wire.obj("threadId" -> Str(threadId), "subthreads" -> Bool(subthreads), "pick" -> pick.encode)
      case SubmitEntries(threadId, confirmed)            =>
        Wire.obj("threadId" -> Str(threadId), "confirmed" -> confirmed.encode)
      case Undo(submissionId)                            => Wire.obj("submissionId" -> Str(submissionId))
      case Audit(submissionId)                           => Wire.obj("submissionId" -> Str(submissionId))
      case Submissions                                   => Wire.obj()
      case Catalog(refresh)                              => Wire.obj("refresh" -> Bool(refresh))
      case Mapping(threadId)                             => Wire.obj("threadId" -> Str(threadId))
      case Assign(threadId, projectId, taskId)           =>
        Wire.obj("threadId" -> Str(threadId), "projectId" -> Str(projectId), "taskId" -> Str(taskId))
      case MarkUnbillable(threadId)                      => Wire.obj("threadId" -> Str(threadId))
      case ClearMapping(threadId)                        => Wire.obj("threadId" -> Str(threadId))
      case ProjectMappings                               => Wire.obj()
      case Outstanding                                   => Wire.obj()
      case SetProjectNotClientWork(projectId, on)        =>
        Wire.obj("projectId" -> Str(projectId), "notClientWork" -> Wire.Bool(on))
      case SetProjectMapping(projectId, zoho)            =>
        Wire.obj(
          "projectId" -> Str(projectId),
          "zoho"      -> Wire.Arr(zoho.map(z => Wire.obj("projectId" -> Str(z.projectId), "taskId" -> Str(z.taskId))))
        )
      case History(clientId, from, to)                   =>
        Wire.obj(
          "clientId" -> Wire.opt(clientId.map(Str(_))),
          "from"     -> Wire.opt(from.map(d => Str(d.iso))),
          "to"       -> Wire.opt(to.map(d => Str(d.iso)))
        )

/** What the plugin tells the page on the "billing" realtime channel. */
enum BillingEvent:
  /** These changes were made: what was computed from what they touch is stale (see `Inputs.affectedBy`). */
  case Changed(changes: Vector[Change])

  /** The run `BillingRpc.Summarize` started for this thread wrote its lines and notes. */
  case SummariesWritten(threadId: String)

  case SummariesFailed(threadId: String, error: String)

  def encode: Wire.Obj =
    this match
      case Changed(changes)                 =>
        Wire.obj("type" -> Wire.Str("changed"), "changes" -> Wire.Arr(changes.map(_.encode)))
      case SummariesWritten(threadId)       =>
        Wire.obj("type" -> Wire.Str("summariesWritten"), "threadId" -> Wire.Str(threadId))
      case SummariesFailed(threadId, error) =>
        Wire.obj("type" -> Wire.Str("summariesFailed"), "threadId" -> Wire.Str(threadId), "error" -> Wire.Str(error))

object BillingEvent:
  def decode(value: Wire): Option[BillingEvent] =
    def field(name: String) = value.field(name).flatMap(_.asStr)
    field("type") match
      case Some("changed")          =>
        value.field("changes").flatMap(_.asArr).map(cs => Changed(cs.flatMap(Change.decode)))
      case Some("summariesWritten") => field("threadId").map(SummariesWritten.apply)
      case Some("summariesFailed")  =>
        for threadId <- field("threadId"); error <- field("error") yield SummariesFailed(threadId, error)
      case _                        => None

object BillingRpc:
  /** Every method name, in the order the plugin registers them. */
  val methods: Vector[String] = Vector(
    "overview",
    "sessionScreen",
    "sharedToDecide",
    "draft",
    "summarize",
    "setExcluded",
    "setNotes",
    "decide",
    "settle",
    "prepareEntries",
    "submitEntries",
    "undo",
    "audit",
    "submissions",
    "catalog",
    "mapping",
    "assign",
    "markUnbillable",
    "clearMapping",
    "projectMappings",
    "outstanding",
    "setProjectMapping",
    "setProjectNotClientWork",
    "history"
  )

  /** The request a method name and its input mean, or what is wrong with the input. */
  def decode(method: String, input: Wire): Either[String, BillingRpc[?]] =
    def required(name: String): Either[String, String] =
      input.field(name).flatMap(_.asStr).filter(_.nonEmpty).toRight(s"$name is required")
    def flag(name: String, default: Boolean): Boolean  = input.field(name).flatMap(_.asBool).getOrElse(default)
    def pick: Either[String, DraftPick]                =
      input.field("pick").flatMap(DraftPick.decode).toRight("pick must be the stretches to draft or \"all\"")
    def date(name: String): Either[String, CivilDate]  =
      required(name).flatMap(s => CivilDate.parseOption(s).toRight(s"$name must be yyyy-MM-dd"))
    def each[A](name: String)(read: Wire => Either[String, A]): Either[String, Vector[A]] =
      input.field(name).flatMap(_.asArr).filter(_.nonEmpty).toRight(s"$name is required").flatMap(
        _.foldLeft(Right(Vector.empty): Either[String, Vector[A]])((done, v) => for d <- done; a <- read(v) yield d :+ a)
      )
    def spans: Either[String, Vector[Span]]            =
      each("windowKeys")(_.asStr.flatMap(Span.parse).toRight("windowKeys must name stretches"))
    def subthreads: Boolean                            = flag("subthreads", default = true)

    method match
      case "overview"          =>
        input.field("since").flatMap(_.asNum).map(_.toLong).toRight("since is required").map(Overview.apply)
      case "sessionScreen"     => Right(SessionScreen(input.field("at").flatMap(_.asNum).map(_.toLong)))
      case "sharedToDecide"    => required("threadId").map(SharedToDecide.apply)
      case "draft"             => for threadId <- required("threadId"); p <- pick yield Draft(threadId, subthreads, p)
      case "summarize"         =>
        for threadId <- required("threadId"); p <- pick yield Summarize(threadId, subthreads, p)
      case "setExcluded"       =>
        spans.map(SetExcluded(_, flag("excluded", default = true)))
      case "setNotes"          =>
        for threadId <- required("threadId"); day <- date("day")
        yield SetNotes(threadId, day, input.field("notes").flatMap(_.asStr).map(_.trim).filter(_.nonEmpty))
      case "decide"            =>
        each("decisions")(d =>
          for
            key        <- d.field("key").flatMap(_.asStr).flatMap(BlockKey.parse).toRight("key must name a shared stretch")
            allocation <- d.field("allocation").fold(Right(None))(a =>
                            Allocation.decode(a).map(Some(_)).toRight("allocation must be wholeTo, portions, or nobody")
                          )
            seen       <- d.field("seen").fold(Right(None))(s =>
                            SeenDivision.decode(s).map(Some(_)).toRight("seen must say how the stretch was divided")
                          )
          yield Decision(key, allocation, seen)
        ).map(Decide(_))
      case "settle"            =>
        for threadId <- required("threadId"); time <- spans yield Settle(threadId, time)
      case "prepareEntries"    =>
        for threadId <- required("threadId"); p <- pick yield PrepareEntries(threadId, subthreads, p)
      case "submitEntries"     =>
        for
          threadId  <- required("threadId")
          confirmed <- input.field("confirmed").flatMap(Confirmed.decode).toRight("confirmed could not be read")
        yield SubmitEntries(threadId, confirmed)
      case "undo"              => required("submissionId").map(Undo.apply)
      case "audit"             => required("submissionId").map(Audit.apply)
      case "submissions"       => Right(Submissions)
      case "catalog"           => Right(Catalog(flag("refresh", default = false)))
      case "mapping"           => required("threadId").map(Mapping.apply)
      case "assign"            =>
        for threadId <- required("threadId"); projectId <- required("projectId"); taskId <- required("taskId")
        yield Assign(threadId, projectId, taskId)
      case "markUnbillable"    => required("threadId").map(MarkUnbillable.apply)
      case "clearMapping"      => required("threadId").map(ClearMapping.apply)
      case "projectMappings"   => Right(ProjectMappings)
      case "outstanding"       => Right(Outstanding)
      case "setProjectMapping" =>
        required("projectId").map(projectId =>
          SetProjectMapping(
            projectId,
            input.field("zoho").flatMap(_.asArr).getOrElse(Vector.empty).flatMap(z =>
              for
                p <- z.field("projectId").flatMap(_.asStr).filter(_.nonEmpty);
                t <- z.field("taskId").flatMap(_.asStr).filter(_.nonEmpty)
              yield ProjectZoho(p, t)
            )
          )
        )
      case "setProjectNotClientWork" =>
        required("projectId").map(projectId =>
          SetProjectNotClientWork(projectId, input.field("notClientWork").flatMap(_.asBool).getOrElse(false))
        )
      case "history"           =>
        def dateIfAny(name: String) = input.field(name).fold(Right(None))(_ => date(name).map(Some(_)))
        for from <- dateIfAny("from"); to <- dateIfAny("to")
        yield History(input.field("clientId").flatMap(_.asStr), from, to)
      case other               => Left(s"unknown method $other")
