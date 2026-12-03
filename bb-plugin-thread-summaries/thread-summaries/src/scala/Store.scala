package threadsummaries

import bbplugin.*
import bbplugin.Dyn.str

import scala.scalajs.js

/** A thread's entry as stored: its rendered text, without the time. */
final case class StoredEntry(seq: Long, at: Long, text: String)

/** A session's summary as written: what it covered (`throughSeq`, the thread's last entry it read) and the brief as of
  * its end.
  */
final case class StoredSummary(
  threadId: String,
  sessionStart: Long,
  sessionEnd: Long,
  throughSeq: Long,
  summary: String,
  brief: String,
  model: String,
  writtenAt: Long)

/** A thread's brief brought up to `before` from its history, for its first summarized session. */
final case class StoredBootstrap(threadId: String, before: Long, throughSeq: Long, brief: String)

final class Store(storage: BbStorageArea):
  private val db = storage.database()
  storage.migrate(
    db,
    js.Array(
      """CREATE TABLE entries (
        |  thread_id TEXT NOT NULL,
        |  seq INTEGER NOT NULL,
        |  at INTEGER NOT NULL,
        |  text TEXT NOT NULL,
        |  PRIMARY KEY (thread_id, seq)
        |)""".stripMargin,
      "CREATE INDEX entries_by_time ON entries (thread_id, at)",
      """CREATE TABLE thread_cursor (
        |  thread_id TEXT PRIMARY KEY,
        |  seq INTEGER NOT NULL
        |)""".stripMargin,
      """CREATE TABLE session_summary (
        |  thread_id TEXT NOT NULL,
        |  session_start INTEGER NOT NULL,
        |  session_end INTEGER NOT NULL,
        |  through_seq INTEGER NOT NULL,
        |  summary TEXT NOT NULL,
        |  brief TEXT NOT NULL,
        |  model TEXT NOT NULL,
        |  written_at INTEGER NOT NULL,
        |  PRIMARY KEY (thread_id, session_start)
        |)""".stripMargin,
      """CREATE TABLE thread_bootstrap (
        |  thread_id TEXT NOT NULL,
        |  before INTEGER NOT NULL,
        |  through_seq INTEGER NOT NULL,
        |  brief TEXT NOT NULL,
        |  PRIMARY KEY (thread_id, before)
        |)""".stripMargin
    )
  )

  private def long(v: js.Dynamic): Long = v.asInstanceOf[Double].toLong

  def cursor(threadId: String): Option[Long] =
    db.prepare("SELECT seq FROM thread_cursor WHERE thread_id = ?").get(threadId).toOption.map(r => long(r.seq))

  /** Adds the entries and moves the cursor past `lastSeq`, together. */
  def append(threadId: String, entries: Seq[StoredEntry], lastSeq: Long): Unit =
    val insert = db.prepare("INSERT OR REPLACE INTO entries (thread_id, seq, at, text) VALUES (?, ?, ?, ?)")
    entries.foreach(e => insert.run(threadId, e.seq.toDouble, e.at.toDouble, e.text))
    val _ = db
      .prepare("INSERT INTO thread_cursor (thread_id, seq) VALUES (?, ?) ON CONFLICT(thread_id) DO UPDATE SET seq = excluded.seq")
      .run(threadId, lastSeq.toDouble)

  /** The thread's entries with `from <= at < until`, oldest first. */
  def entries(threadId: String, from: Long, until: Option[Long]): Vector[StoredEntry] =
    db.prepare("SELECT seq, at, text FROM entries WHERE thread_id = ? AND at >= ? AND at < ? ORDER BY seq")
      .all(threadId, from.toDouble, until.fold(Double.MaxValue)(_.toDouble))
      .toVector
      .map(r => StoredEntry(long(r.seq), long(r.at), str(r.text)))

  /** The thread's entries with `seq > afterSeq` and `at < before`, oldest first. */
  def entriesBefore(threadId: String, afterSeq: Long, before: Long): Vector[StoredEntry] =
    db.prepare("SELECT seq, at, text FROM entries WHERE thread_id = ? AND seq > ? AND at < ? ORDER BY seq")
      .all(threadId, afterSeq.toDouble, before.toDouble)
      .toVector
      .map(r => StoredEntry(long(r.seq), long(r.at), str(r.text)))

  /** The first and last time of the thread's entries in `[from, until)`, if it has any. */
  def span(threadId: String, from: Long, until: Long): Option[(Long, Long)] =
    db.prepare("SELECT MIN(at) AS first, MAX(at) AS last FROM entries WHERE thread_id = ? AND at >= ? AND at < ?")
      .get(threadId, from.toDouble, until.toDouble)
      .toOption
      .filter(r => r.first != null && !js.isUndefined(r.first))
      .map(r => (long(r.first), long(r.last)))

  private def summaryOf(r: js.Dynamic): StoredSummary =
    StoredSummary(str(r.thread_id), long(r.session_start), long(r.session_end), long(r.through_seq), str(r.summary), str(r.brief), str(r.model), long(r.written_at))

  def summary(threadId: String, sessionStart: Long): Option[StoredSummary] =
    db.prepare("SELECT * FROM session_summary WHERE thread_id = ? AND session_start = ?").get(threadId, sessionStart.toDouble).toOption.map(summaryOf)

  /** The thread's summaries of sessions starting in `[from, to)`, oldest first. */
  def summaries(threadId: String, from: Long, to: Long): Vector[StoredSummary] =
    db.prepare("SELECT * FROM session_summary WHERE thread_id = ? AND session_start >= ? AND session_start < ? ORDER BY session_start")
      .all(threadId, from.toDouble, to.toDouble).toVector.map(summaryOf)

  /** The thread's latest summary of a session starting before `before`. */
  def latestSummaryBefore(threadId: String, before: Long): Option[StoredSummary] =
    db.prepare("SELECT * FROM session_summary WHERE thread_id = ? AND session_start < ? ORDER BY session_start DESC LIMIT 1")
      .get(threadId, before.toDouble).toOption.map(summaryOf)

  /** The thread's newest brief of any kind: its latest summary's, else its latest bootstrap's. */
  def latestBrief(threadId: String): Option[String] =
    latestSummaryBefore(threadId, Long.MaxValue).map(_.brief)
      .orElse(db.prepare("SELECT brief FROM thread_bootstrap WHERE thread_id = ? ORDER BY before DESC LIMIT 1").get(threadId).toOption.map(r => str(r.brief)))

  def putSummary(s: StoredSummary): Unit =
    val _ = db
      .prepare(
        "INSERT OR REPLACE INTO session_summary (thread_id, session_start, session_end, through_seq, summary, brief, model, written_at) " +
          "VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
      )
      .run(s.threadId, s.sessionStart.toDouble, s.sessionEnd.toDouble, s.throughSeq.toDouble, s.summary, s.brief, s.model, s.writtenAt.toDouble)

  /** The thread's latest bootstrap whose history ends at or before `before`. */
  def bootstrap(threadId: String, before: Long): Option[StoredBootstrap] =
    db.prepare("SELECT * FROM thread_bootstrap WHERE thread_id = ? AND before <= ? ORDER BY before DESC LIMIT 1")
      .get(threadId, before.toDouble)
      .toOption
      .map(r => StoredBootstrap(str(r.thread_id), long(r.before), long(r.through_seq), str(r.brief)))

  def putBootstrap(b: StoredBootstrap): Unit =
    val _ = db
      .prepare("INSERT OR REPLACE INTO thread_bootstrap (thread_id, before, through_seq, brief) VALUES (?, ?, ?, ?)")
      .run(b.threadId, b.before.toDouble, b.throughSeq.toDouble, b.brief)

  def counts(): (Long, Long, Long) =
    def count(table: String) = long(db.prepare(s"SELECT COUNT(*) AS n FROM $table").get().toOption.get.n)
    (count("entries"), count("session_summary"), count("thread_bootstrap"))
