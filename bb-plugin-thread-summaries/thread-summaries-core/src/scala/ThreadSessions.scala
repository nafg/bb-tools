package threadsummariescore

import activitycore.Session

/** Which session each of a thread's entries belongs to. A session owns everything from its start up to the next
  * session's start, so an entry between two sessions (agent work that ran on after the user left, an automation's
  * turn) belongs to the session before it, and a session is closed, and its entries final, once the next one begins.
  */
object ThreadSessions:
  /** The session `at` falls in: the latest one starting at or before it. None before the first session. */
  def owner(sessions: Seq[Session], at: Long): Option[Session] =
    sessions.takeWhile(_.start <= at).lastOption

  /** The end of what `session` owns: the next session's start, or None while it is the latest. */
  def ownedUntil(sessions: Seq[Session], session: Session): Option[Long] =
    sessions.find(_.start > session.start).map(_.start)

  /** The entries of `entries` that `session` owns. `sessions` are every session, oldest first. */
  def entriesOf[A <: Activity](sessions: Seq[Session], session: Session, entries: Seq[A]): Vector[A] =
    val until = ownedUntil(sessions, session)
    entries.iterator.filter(e => e.at >= session.start && until.forall(e.at < _)).toVector
