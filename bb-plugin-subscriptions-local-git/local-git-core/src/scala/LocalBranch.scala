package localgitcore

import subscriptionsource.*

/** The event types of git repositories on the machine running bb. */
object LocalGitTypes:
  val branch    = "git.branch"
  val moved     = "git.branch.moved"
  val forward   = "git.branch.moved.forward"
  val rewritten = "git.branch.moved.rewritten"

  val root: EventType = EventType(
    "git",
    "git repositories on the machine running bb",
    children = List(
      EventType(
        branch,
        "it moves",
        subject = Some(SubjectKind("the repository's absolute path and the branch, such as /home/me/project#main")),
        children = List(
          EventType(
            moved,
            "it moves, with the new commits' subjects",
            attributes = List(Attribute("from", "the commit before"), Attribute("to", "the commit after")),
            children = List(
              EventType(forward, "it gets new commits, keeping the ones it had"),
              EventType(rewritten, "it no longer has the commit it was at, after a reset, rebase or amend")
            )
          )
        )
      )
    )
  )

/** A branch of a git repository on the machine running bb, written `<absolute path>#<branch>`. */
final case class LocalBranch(repo: String, branch: String):
  def written: String = s"$repo#$branch"
  def label: String   = s"$branch in $repo"

object LocalBranch:
  private val Written = """^(/[^#]*[^#/])/?#(.+)$""".r

  def parse(input: String): Either[String, LocalBranch] = input.trim match
    case Written(repo, branch) => Right(LocalBranch(repo, branch))
    case _                     => Left(s"write a local branch as /absolute/path/to/repo#branch, not $input")

/** The commits a branch gained since it was last seen: how many, and the subjects of the newest few. `rewritten`
  * means the earlier commit is no longer in the branch's history (a reset or force-update), so the commits are the
  * ones the new tip has that the old one didn't.
  */
final case class Movement(count: Int, subjects: List[String], rewritten: Boolean)

object LocalBranchWatch:
  private val MaxSubjects = 10

  def encode(sha: String): String = s"local-branch $sha"

  def decode(s: String): Either[String, String] = s.split(' ').toList match
    case "local-branch" :: sha :: Nil => Right(sha)
    case _                           => Left(s"unreadable stored state: $s")

  /** The event of `b` moving from `from` to `to`. `movement` describes the move when git could say; without it, the
    * event says only that the branch moved, as git couldn't tell whether it moved forward.
    */
  def moved(b: LocalBranch, from: String, to: String, movement: Option[Movement]): Event =
    val (eventType, verb) = movement match
      case Some(m) if m.rewritten => (LocalGitTypes.rewritten, "was rewritten")
      case Some(_)                => (LocalGitTypes.forward, "moved")
      case None                   => (LocalGitTypes.moved, "moved")
    val what = s"${b.label} $verb from ${from.take(10)} to ${to.take(10)}."
    val text = movement match
      case None | Some(Movement(0, _, _)) => what
      case Some(Movement(count, subjects, _)) =>
        val shown = subjects.take(MaxSubjects)
        val more  = if count > shown.size then s" and ${count - shown.size} more" else ""
        val noun  = if count == 1 then "commit" else "commits"
        s"$what $count new $noun: ${shown.mkString("; ")}$more."
    Event(eventType, text, Map("from" -> AttributeValue.One(from), "to" -> AttributeValue.One(to)))

  /** What happened to `b` since `previous` (its last tip), and what to remember. `movement` describes a change of tip,
    * when git could say. A first check reports nothing.
    */
  def check(b: LocalBranch, previous: Option[String], now: String, movement: Option[Movement]): CheckResult =
    CheckResult(
      state = encode(now),
      label = b.label,
      summary = s"at commit ${now.take(10)}",
      link = b.written,
      events = previous.filter(_ != now).toList.map(moved(b, _, now, movement)),
      finished = false
    )
