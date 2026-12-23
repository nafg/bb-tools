package billingcore

/** What a thread's `billing` metadata namespace says about it. */
enum MappingEntry:
  /** `zoho` names a project and task. */
  case Assigned(target: ZohoTarget)

  /** `zoho` is explicitly null: not billable, and neither ancestors nor the project default are consulted. */
  case Unbillable

  /** No `zoho` key: inherit from the nearest ancestor that has one, else the bb project's default. */
  case Absent

/** Which rule decided where a thread's time belongs. */
enum MappingSource:
  /** The entry on this thread (`threadId` is the thread itself) or on the nearest ancestor with one. */
  case Thread(threadId: String)

  /** The rule of the bb project of the topmost thread in the chain that has one (see [[ProjectRule]]). */
  case Project

/** What a bb project says about threads that choose nothing. */
enum ProjectRule:
  /** It maps to exactly one Zoho project with a default task. */
  case Default(target: ZohoTarget)

  /** It is marked not client work. */
  case NotClientWork

object Mapping:
  /** The thread whose ledger and submissions cover `threadId`: the topmost ancestor reached through threads that all
    * bill to the same place as it.
    */
  def billingRoot(threadId: String, ancestorsParentFirst: Seq[String], billsTo: String => Option[ZohoTarget]): String =
    val target = billsTo(threadId)
    ancestorsParentFirst.takeWhile(a => target.nonEmpty && billsTo(a) == target).lastOption.getOrElse(threadId)

  /** The project rule a thread falls back to: that of the topmost thread in its chain whose bb project has one, so a
    * thread follows its parent rather than its own bb project. `ruleOf` answers for a thread id.
    */
  def projectRuleFor(
    threadId: String,
    ancestorsParentFirst: Seq[String],
    ruleOf: String => Option[ProjectRule]): Option[ProjectRule] =
    (ancestorsParentFirst.reverse :+ threadId).iterator.flatMap(ruleOf(_)).nextOption()

  /** Where a thread's time belongs: its own entry if it has one, else the nearest ancestor's (parent first), else the
    * bb project's rule when it has one. Nothing anywhere leaves it unchosen.
    */
  def resolve(
    threadId: String,
    ancestorsParentFirst: Seq[String],
    entries: String => MappingEntry,
    projectRule: Option[ProjectRule]): Resolved =
    (threadId +: ancestorsParentFirst).iterator
      .map(t => t -> entries(t))
      .collectFirst {
        case (t, MappingEntry.Assigned(target)) => Resolved.Billable(target, MappingSource.Thread(t))
        case (t, MappingEntry.Unbillable)       => Resolved.NotClientWork(MappingSource.Thread(t))
      }
      .getOrElse(
        projectRule match
          case Some(ProjectRule.Default(target)) => Resolved.Billable(target, MappingSource.Project)
          case Some(ProjectRule.NotClientWork)   => Resolved.NotClientWork(MappingSource.Project)
          case None                              => Resolved.Unchosen
      )

/** Where a thread's time bills, and the rule that says so. */
enum Resolved:
  case Billable(to: ZohoTarget, by: MappingSource)
  case NotClientWork(by: MappingSource)

  /** Nothing on the thread, above it, or in its bb project says whether it is client work. */
  case Unchosen

  def target: Option[ZohoTarget] =
    this match
      case Billable(to, _)                  => Some(to)
      case NotClientWork(_) | Unchosen      => None

  def source: Option[MappingSource] =
    this match
      case Billable(_, by)  => Some(by)
      case NotClientWork(by) => Some(by)
      case Unchosen          => None

  def encode: Wire.Obj =
    Wire.obj(
      "target" -> Wire.opt(target.map(_.encode)),
      "source" -> Wire.opt(source.map {
        case MappingSource.Thread(id) => Wire.obj("kind" -> Wire.Str("thread"), "threadId" -> Wire.Str(id))
        case MappingSource.Project    => Wire.obj("kind" -> Wire.Str("project"))
      })
    )

object Resolved:
  /** None for a value that is not one of the three, such as a target with no rule behind it. */
  def decode(value: Wire): Option[Resolved] =
    val source = value.field("source").map(s =>
      s.field("kind").flatMap(_.asStr) match
        case Some("thread")  => s.field("threadId").flatMap(_.asStr).map(MappingSource.Thread.apply)
        case Some("project") => Some(MappingSource.Project)
        case _               => None
    )
    (value.field("target").map(ZohoTarget.decode), source) match
      case (None, None)                       => Some(Unchosen)
      case (None, Some(Some(by)))             => Some(NotClientWork(by))
      case (Some(Some(to)), Some(Some(by)))   => Some(Billable(to, by))
      case _                                  => None

/** A Zoho project and task a bb project's threads may bill to. */
final case class ProjectZoho(projectId: String, taskId: String)

object ProjectMapping:
  /** Whether a thread whose bb project bills to `mapped` may choose Zoho task `taskId` of project `projectId`: only
    * one of those pairs; else why not, for the user.
    */
  def mayChoose(mapped: Seq[ProjectZoho], projectId: String, taskId: String): Either[String, Unit] =
    if mapped.contains(ProjectZoho(projectId, taskId)) then Right(())
    else if mapped.isEmpty then
      Left("The thread's bb project bills to no Zoho project yet: add one to the bb project first (Billing > Projects, or bb billing project-zoho).")
    else
      Left("The thread's bb project does not bill to that Zoho project and task: a thread bills only to one its bb project bills to (Billing > Projects, or bb billing project-zoho, adds one).")

  /** The default for threads of a bb project: only when it maps to exactly one Zoho project. */
  def default(mapped: Seq[ProjectZoho], target: (String, String) => Option[ZohoTarget]): Option[ZohoTarget] =
    mapped match
      case Seq(only) => target(only.projectId, only.taskId)
      case _         => None
