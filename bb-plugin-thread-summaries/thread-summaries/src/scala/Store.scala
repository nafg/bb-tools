package threadsummaries

import bbplugin.*
import bbplugin.Dyn.str
import threadsummariescore.{ClosedSessions, StretchKey}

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

/** The invoice line of one stretch, written from its session's summary as of `throughSeq` (-1 when the session had
  * none).
  */
final case class StoredLine(windowKey: String, throughSeq: Long, line: String)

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
        |)""".stripMargin,
      """CREATE TABLE runs (
        |  at INTEGER NOT NULL,
        |  thread_id TEXT NOT NULL,
        |  kind TEXT NOT NULL,
        |  model TEXT NOT NULL,
        |  input_tokens INTEGER NOT NULL,
        |  cache_read_tokens INTEGER NOT NULL,
        |  cache_creation_tokens INTEGER NOT NULL,
        |  output_tokens INTEGER NOT NULL,
        |  cost_usd REAL NOT NULL,
        |  week_utilization REAL
        |)""".stripMargin,
      """CREATE TABLE stretch_line (
        |  window_key TEXT PRIMARY KEY,
        |  through_seq INTEGER NOT NULL,
        |  line TEXT NOT NULL,
        |  model TEXT NOT NULL,
        |  written_at INTEGER NOT NULL
        |)""".stripMargin,
      """CREATE TABLE closed_sessions (
        |  id INTEGER PRIMARY KEY CHECK (id = 0),
        |  finished_through INTEGER NOT NULL,
        |  written_at_close INTEGER
        |)""".stripMargin
    )
  )

  /** One model call: `kind` is `session`, `bootstrap`, `lines` or `notes` (for no thread). */
  def recordRun(threadId: String, kind: String, model: String, usage: Usage): Unit =
    val _ = db
      .prepare(
        "INSERT INTO runs (at, thread_id, kind, model, input_tokens, cache_read_tokens, cache_creation_tokens, output_tokens, cost_usd, week_utilization) " +
          "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      )
      .run(
        js.Date.now(), threadId, kind, model, usage.inputTokens.toDouble, usage.cacheReadTokens.toDouble,
        usage.cacheCreationTokens.toDouble, usage.outputTokens.toDouble, usage.costUsd,
        usage.weekUtilization.fold[js.Any](null)(u => u)
      )

  /** Calls since `since`: how many, their tokens in and out (cache reads and writes counted in), their list cost, and
    * the 7-day utilization reported by the first and the last of them.
    */
  def runTotals(since: Long): (Long, Long, Long, Double, Option[Double], Option[Double]) =
    val r = db.prepare(
      "SELECT COUNT(*) AS n, COALESCE(SUM(input_tokens + cache_read_tokens + cache_creation_tokens), 0) AS tin, " +
        "COALESCE(SUM(output_tokens), 0) AS tout, COALESCE(SUM(cost_usd), 0) AS cost FROM runs WHERE at >= ?"
    ).get(since.toDouble).toOption.get
    def week(order: String) =
      db.prepare(s"SELECT week_utilization AS u FROM runs WHERE at >= ? AND week_utilization IS NOT NULL ORDER BY at $order LIMIT 1")
        .get(since.toDouble).toOption.map(_.u.asInstanceOf[Double])
    (long(r.n), long(r.tin), long(r.tout), r.cost.asInstanceOf[Double], week("ASC"), week("DESC"))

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

  def line(windowKey: String): Option[StoredLine] =
    db.prepare("SELECT window_key, through_seq, line FROM stretch_line WHERE window_key = ?").get(windowKey).toOption
      .map(r => StoredLine(str(r.window_key), long(r.through_seq), str(r.line)))

  /** The line to show for a stretch: its own, else the one written when the stretch was shorter by at most
    * `MaxGrowthMs`. A stretch the user is still in grows by the minute, and changes its key as it does.
    */
  def lineToShow(stretch: StretchKey): Option[StoredLine] =
    line(stretch.text).orElse {
      // Every key of a stretch starting there sorts between these two: '}' is the character after '|'.
      val prefix = s"${stretch.threadId}|${stretch.start}"
      db.prepare("SELECT window_key, through_seq, line FROM stretch_line WHERE window_key > ? AND window_key < ?")
        .all(s"$prefix|", s"$prefix}").toVector
        .flatMap(r => StretchKey.parse(str(r.window_key)).toOption.map(_.end -> StoredLine(str(r.window_key), long(r.through_seq), str(r.line))))
        .filter((end, _) => end < stretch.end && stretch.end - end <= MaxGrowthMs)
        .maxByOption(_._1).map(_._2)
    }

  private val MaxGrowthMs = 10 * 60_000L

  def putLine(l: StoredLine, model: String): Unit =
    val _ = db
      .prepare("INSERT OR REPLACE INTO stretch_line (window_key, through_seq, line, model, written_at) VALUES (?, ?, ?, ?, ?)")
      .run(l.windowKey, l.throughSeq.toDouble, l.line, model, js.Date.now())

  /** How far the writing of closed sessions has got; None before it first runs. */
  def closedSessions(): Option[ClosedSessions] =
    db.prepare("SELECT finished_through, written_at_close FROM closed_sessions").get().toOption
      .map(r => ClosedSessions(long(r.finished_through), Dyn.number(r.written_at_close).map(_.toLong)))

  def putClosedSessions(c: ClosedSessions): Unit =
    val _ = db
      .prepare("INSERT OR REPLACE INTO closed_sessions (id, finished_through, written_at_close) VALUES (0, ?, ?)")
      .run(c.finishedThrough.toDouble, c.writtenAtClose.fold[js.Any](null)(_.toDouble))

  /** How many entries, session summaries, bootstrapped briefs and stretch lines are stored. */
  def counts(): (Long, Long, Long, Long) =
    def count(table: String) = long(db.prepare(s"SELECT COUNT(*) AS n FROM $table").get().toOption.get.n)
    (count("entries"), count("session_summary"), count("thread_bootstrap"), count("stretch_line"))
