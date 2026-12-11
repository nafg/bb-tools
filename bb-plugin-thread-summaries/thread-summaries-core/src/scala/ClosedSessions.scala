package threadsummariescore

import activitycore.{Session, Sessions}

/** How far the writing of sessions as they close has got.
  *
  * A session is written when it closes: once the gap that ends a session has passed since its end. It is written again
  * when the next session begins, for whatever its threads did in between (agent work that ran on after it), and with
  * that it is finished.
  *
  * @param finishedThrough
  *   sessions starting at or before this are finished
  * @param writtenAtClose
  *   the start of the session written at its close and not finished yet
  */
final case class ClosedSessions(finishedThrough: Long, writtenAtClose: Option[Long]):
  /** The oldest session to write now, if any. `sessions` are oldest first. */
  def next(sessions: Vector[Session], now: Long, gapMs: Long = Sessions.DefaultGapMs): Option[Session] =
    sessions.find(_.start > finishedThrough).filter(s =>
      isFollowed(s, sessions) || (now - s.end >= gapMs && !writtenAtClose.contains(s.start))
    )

  /** With `session`, which [[next]] gave for `sessions`, written. */
  def written(session: Session, sessions: Vector[Session]): ClosedSessions =
    if isFollowed(session, sessions) then ClosedSessions(session.start, None)
    else copy(writtenAtClose = Some(session.start))

  private def isFollowed(session: Session, sessions: Vector[Session]): Boolean = sessions.exists(_.start > session.start)
