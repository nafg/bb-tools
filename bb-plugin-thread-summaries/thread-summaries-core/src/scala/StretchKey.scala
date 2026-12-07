package threadsummariescore

/** A stretch of the user's attention on one thread, `[start, end)`, as its window key names it
  * (`activitycore.Window.key`).
  */
final case class StretchKey(threadId: String, start: Long, end: Long):
  def text: String = s"$threadId|$start|$end"

object StretchKey:
  def parse(text: String): Either[String, StretchKey] =
    text.split('|') match
      case Array(threadId, start, end) if threadId.nonEmpty =>
        (for s <- start.toLongOption; e <- end.toLongOption if e > s yield StretchKey(threadId, s, e))
          .toRight(s"not a window key: $text")
      case _                                                => Left(s"not a window key: $text")
