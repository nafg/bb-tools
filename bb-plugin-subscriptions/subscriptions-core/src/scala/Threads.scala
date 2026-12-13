package subscriptionscore

import subscriptionsource.*

/** The event types of bb threads, which this plugin checks itself. */
object ThreadTypes:
  val thread    = "bb.thread"
  val ended     = "bb.thread.ended"
  val archived  = "bb.thread.ended.archived"
  val deleted   = "bb.thread.ended.deleted"
  val turn      = "bb.thread.turn"
  val turnEnded = "bb.thread.turn.ended"

  val root: EventType = EventType(
    "bb",
    "bb itself",
    children = List(
      EventType(
        thread,
        "it finishes a turn, or is archived or deleted",
        subject = Some(SubjectKind("the thread's id (thr_…)", endsWhen = Some("it is archived or deleted"))),
        attributes = List(Attribute("title", "the thread's title")),
        children = List(
          EventType(
            ended,
            "it is archived or deleted, with its last reply",
            children = List(EventType(archived, "it is archived"), EventType(deleted, "it is deleted"))
          ),
          EventType(
            turn,
            "it finishes a turn",
            children = List(
              EventType(
                turnEnded,
                "it finishes a turn, with when the turn started and ended, and the files in its folder and the moves of " +
                  "its branch meanwhile",
                attributes = List(
                  Attribute(
                    "files",
                    "the files and folders in the thread's folder, other than what git ignores, that changed between " +
                      "the turn's start and end, by whoever changed them; a folder ends in /, and is listed when " +
                      "something in it was added or removed"
                  ),
                  Attribute(
                    "commits",
                    "each move of the thread's branch between the turn's start and end, as git logged it: the commit " +
                      "it moved to and how, such as a commit, amend, rebase or reset"
                  )
                )
              )
            )
          )
        )
      )
    )
  )

object ThreadSubject:
  private val Id = """^(?:@thread:)?(thr_[a-z0-9]+)$""".r

  /** A thread is written by its id, with or without the `@thread:` of a thread link. */
  def resolve(subject: String): Resolution = subject.trim match
    case Id(id) => Resolution.Resolved(id, s"@thread:$id")
    case _      => Resolution.Invalid(s"a thread is written by its id, thr_…, not $subject")

/** Whether a bb thread is still open. */
enum ThreadLife:
  case Open, Archived, Deleted

/** What is remembered of a watched thread: whether it was open, and, while its turns are watched, where in its log the
  * last turn already reported ended (0 when none had).
  */
final case class ThreadState(life: ThreadLife, lastTurnEnd: Option[Long])

/** A thread's turns, as its log records them. */
object Turns:
  /** A turn starting or ending: where it is in the thread's log, and when, in epoch milliseconds. */
  final case class Boundary(seq: Long, at: Long, ended: Boolean)

  /** A turn that has ended: when it started and ended, in epoch milliseconds, and where in the log it ended. */
  final case class Turn(startedAt: Long, endedAt: Long, endSeq: Long)

  /** The turns that both start and end among `boundaries`, which are in the log's order. */
  def finished(boundaries: Seq[Boundary]): List[Turn] =
    boundaries
      .foldLeft((Option.empty[Boundary], List.empty[Turn])) {
        case ((_, turns), start) if !start.ended => (Some(start), turns)
        case ((Some(start), turns), end)         => (None, Turn(start.at, end.at, end.seq) :: turns)
        case ((None, turns), _)                  => (None, turns)
      }
      ._2
      .reverse

/** Git's log of where a branch has pointed: its reflog. */
object BranchLog:
  /** One move of the branch: when, in epoch seconds, the commit it moved to, and git's note of how. */
  final case class Move(at: Long, commit: String, how: String)

  // <old> <new> <committer name> <<email>> <seconds> <zone>\t<note>
  private val Line = """^[0-9a-f]+ ([0-9a-f]+) .*> (\d+) [+-]\d{4}\t(.*)$""".r

  /** The moves in a reflog file's text, oldest first; a line that isn't one is left out. */
  def moves(reflog: String): List[Move] =
    reflog.linesIterator.collect { case Line(commit, at, how) => Move(at.toLong, commit, how) }.toList

object ThreadWatch:
  private val MaxFilesListed = 100

  def encode(state: ThreadState): String = s"thread ${state.life}" + state.lastTurnEnd.fold("")(seq => s" turn-end $seq")

  def decode(s: String): Either[String, ThreadState] =
    val unreadable = Left(s"unreadable stored state: $s")
    s.split(' ').toList match
      case "thread" :: life :: rest =>
        val lastTurnEnd = rest match
          case Nil                      => Right(None)
          case "turn-end" :: seq :: Nil => seq.toLongOption.fold(unreadable)(seq => Right(Some(seq)))
          case _                        => unreadable
        for
          life        <- scala.util.Try(ThreadLife.valueOf(life)).toEither.left.map(_.getMessage)
          lastTurnEnd <- lastTurnEnd
        yield ThreadState(life, lastTurnEnd)
      case _ => unreadable

  /** The event of thread `threadId`'s turn ending, where `modified` are the paths in `folder` that changed during it,
    * `moves` how its branch moved during it, and `started` and `ended` say when the turn did.
    */
  def turnEnded(
      threadId: String,
      title: String,
      folder: String,
      started: String,
      ended: String,
      modified: List[String],
      moves: List[BranchLog.Move]
  ): Event =
    val shown = modified.take(MaxFilesListed).map("\n  " + _).mkString
    val more  = if modified.size > MaxFilesListed then s"\n  and ${modified.size - MaxFilesListed} more" else ""
    val files =
      if modified.isEmpty then s"Nothing in $folder changed during it."
      else s"Changed in $folder during it:$shown$more"
    val commits = moves.map(m => s"${m.commit.take(10)} ${m.how}")
    val branch  = if commits.isEmpty then "" else "\nIts branch moved:" + commits.map("\n  " + _).mkString
    Event(
      ThreadTypes.turnEnded,
      s"@thread:$threadId finished a turn that started at $started and ended at $ended. $files$branch",
      Map(
        "title"   -> AttributeValue.One(title),
        "files"   -> AttributeValue.Many(modified),
        "commits" -> AttributeValue.Many(commits)
      )
    )

  /** What happened to thread `threadId` since `previous`, and what to remember. `title` and `lastReply` are the
    * watched thread's, for the event of its ending. `turnsEnded` are the events of its turns ending since `previous`,
    * and `lastTurnEnd` where in its log the last of them ended; both are left out while its turns aren't watched. A
    * first check reports nothing.
    */
  def check(
      threadId: String,
      previous: Option[ThreadLife],
      now: ThreadLife,
      title: String,
      lastReply: Option[String],
      turnsEnded: List[Event] = Nil,
      lastTurnEnd: Option[Long] = None
  ): CheckResult =
    val ending = (previous, now) match
      case (Some(ThreadLife.Open), ThreadLife.Archived) => Some((ThreadTypes.archived, "was archived"))
      case (Some(ThreadLife.Open), ThreadLife.Deleted)  => Some((ThreadTypes.deleted, "was deleted"))
      case _                                            => None
    val endingEvents = ending.toList.map { (eventType, how) =>
      val quote = lastReply.map(Text.excerpt).filter(_.nonEmpty).fold("")(r => "\nIts last reply:\n" + Text.quoted(r))
      Event(eventType, s"Thread \"$title\" (@thread:$threadId) $how.$quote", Map("title" -> AttributeValue.One(title)))
    }
    CheckResult(
      state = encode(ThreadState(now, lastTurnEnd)),
      label = s"@thread:$threadId",
      summary = now.toString.toLowerCase,
      link = s"@thread:$threadId",
      events = turnsEnded ++ endingEvents,
      finished = now != ThreadLife.Open
    )
