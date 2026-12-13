package subscriptionscore

import subscriptionsource.*

/** The event types of bb threads, which this plugin checks itself. */
object ThreadTypes:
  val thread   = "bb.thread"
  val ended    = "bb.thread.ended"
  val archived = "bb.thread.ended.archived"
  val deleted  = "bb.thread.ended.deleted"

  val root: EventType = EventType(
    "bb",
    "bb itself",
    children = List(
      EventType(
        thread,
        "it is archived or deleted",
        subject = Some(SubjectKind("the thread's id (thr_…)", endsWhen = Some("it is archived or deleted"))),
        attributes = List(Attribute("title", "the thread's title")),
        children = List(
          EventType(
            ended,
            "it is archived or deleted, with its last reply",
            children = List(EventType(archived, "it is archived"), EventType(deleted, "it is deleted"))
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

object ThreadWatch:
  def encode(life: ThreadLife): String = s"thread $life"

  def decode(s: String): Either[String, ThreadLife] = s.split(' ').toList match
    case "thread" :: life :: Nil => scala.util.Try(ThreadLife.valueOf(life)).toEither.left.map(_.getMessage)
    case _                       => Left(s"unreadable stored state: $s")

  /** What happened to thread `threadId` since `previous`, and what to remember. `title` and `lastReply` are the
    * watched thread's, for the event of its ending. A first check reports nothing.
    */
  def check(threadId: String, previous: Option[ThreadLife], now: ThreadLife, title: String, lastReply: Option[String]): CheckResult =
    val ending = (previous, now) match
      case (Some(ThreadLife.Open), ThreadLife.Archived) => Some((ThreadTypes.archived, "was archived"))
      case (Some(ThreadLife.Open), ThreadLife.Deleted)  => Some((ThreadTypes.deleted, "was deleted"))
      case _                                            => None
    val events = ending.toList.map { (eventType, how) =>
      val quote = lastReply.map(Text.excerpt).filter(_.nonEmpty).fold("")(r => "\nIts last reply:\n" + Text.quoted(r))
      Event(eventType, s"Thread \"$title\" (@thread:$threadId) $how.$quote", Map("title" -> AttributeValue.One(title)))
    }
    CheckResult(
      state = encode(now),
      label = s"@thread:$threadId",
      summary = now.toString.toLowerCase,
      link = s"@thread:$threadId",
      events = events,
      finished = now != ThreadLife.Open
    )
