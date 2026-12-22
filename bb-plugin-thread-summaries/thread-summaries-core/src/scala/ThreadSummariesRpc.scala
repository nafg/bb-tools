package threadsummariescore

/** The thread-summaries plugin's RPC surface, for plugins that read its summaries.
  *
  * Times are epoch milliseconds. A stretch is named by its window key, `threadId|start|end` (see [[StretchKey]]).
  *
  *   - `stretchLines`: input `{ windowKeys }`, output `{ lines: [{ windowKey, line }] }`: the stored line of each
  *     stretch that has one, or had one shortly before it grew to this end.
  *   - `dayNotes`: input `{ days: [{ day, lines }] }`, output `{ notes: [{ day, notes }] }`: the notes of each day's
  *     time entry, written anew from the lines of that day's stretches, at most 500 characters each. The call lasts as
  *     long as the model takes, so ask for a few days at a time.
  *   - `dayEntries`: input `{ days: [{ day, stretches: [{ line, ms }] }] }`, output `{ days: [{ day, entries: [{ stretches,
  *     notes }] }] }`: each day's stretches grouped into time entries, one per piece of work, `stretches` being the
  *     numbers (from 1) of those it covers and `notes` meant to be at most 500 characters, though now and
  *     then they are longer. Every stretch is in exactly one entry.
  *     The model is asked to put a stretch of under a minute in the entry it has most to do with, but may not. The
  *     call lasts as long as the model takes, so ask for a few days at a time.
  *   - `summaries`: input `{ threadIds, from, to }`, output `{ summaries: [{ threadId, start, end, summary, brief }]
  *     }`: the stored summaries of the sessions starting in `[from, to)`, with the thread's brief as of each one's end.
  *   - `ensure`: input `{ windowKeys }` or `{ threadIds, from, to }`, output `{ runId }`. Starts writing what is
  *     missing or stale of those stretches' lines, or of those sessions' summaries, and answers at once.
  *   - `awaitRun`: input `{ runId }`, output `{ done, failures: [{ threadId, error }] }`. Answers when the run ends, or
  *     with `done: false` after [[AwaitMs]]; ask again then. What a run wrote before a failure is stored. Fails for a
  *     run the plugin does not know, as after it restarts, which ends every run.
  */
object ThreadSummariesRpc:
  val PluginId     = "thread-summaries"
  val StretchLines = "stretchLines"
  val DayNotes     = "dayNotes"
  val DayEntries   = "dayEntries"
  val Summaries    = "summaries"
  val Ensure       = "ensure"
  val AwaitRun     = "awaitRun"

  /** How long `awaitRun` waits; bb gives a call between plugins up after 75 seconds. */
  val AwaitMs: Int = 50_000
