package activitycore

/** The start or the end of a shell command an agent ran, at `at` in epoch milliseconds. Both carry the same `itemId`. */
final case class CommandEvent(itemId: String, command: String, at: Long, completed: Boolean)

object CommandEvent:
  private val ThreadSpawn = """\bthread\s+spawn\b""".r

  /** Whether a command that spawns a bb thread was running at `at`, given the thread's command events around then. */
  def spawnRunningAt(events: Iterable[CommandEvent], at: Long): Boolean =
    val ended = events.filter(e => e.completed && e.at < at).map(_.itemId).toSet
    events.exists(e => !e.completed && e.at <= at && !ended(e.itemId) && ThreadSpawn.findFirstIn(e.command).isDefined)
