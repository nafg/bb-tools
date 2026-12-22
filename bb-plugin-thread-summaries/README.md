# bb-plugin-thread-summaries

Reads each bb thread's events once, in order, and writes from them what
reports and billing need. The model is run with the `claude` CLI, without
tools, MCP servers or a saved session.

- **Session summary**: dated working notes on what happened in one thread
  during one session. A session is a cluster of your attention across all
  threads, kept open by agent work you set going, and ended by two quiet hours
  (`activitycore.Sessions`, from the activity recorder's data). A session owns
  everything in a thread until the next session starts.
- **Brief**: what a thread is for, what has been decided and done, and where it
  stands, in at most 1,500 words. Each run gets the thread's brief, and that of
  its parent, as context, and returns it rewritten. A thread with history from
  before its first summarized session is read from its start once, in chunks.
- **Stretch line**: what one stretch of your attention produced, worded for a
  client's invoice. It is written from the session's summary, so the two agree.
- **Time entries**: a day's stretches grouped by the piece of work they were,
  with an entry's notes, when billing asks. Not stored.

A session closes after two hours in which you gave no thread your attention and
no agent you set going was working. Every ten minutes the plugin looks for one
that has, and writes the summaries of its threads. It writes them again when
the next session begins, for what those threads did in between.

A summary is final once the next session has begun. The latest session's is
written again when the thread has moved since, and so are its lines when they
are asked for again.

Workflow workers and side chats are covered, with the thread they work for as
context. Other hidden threads (recap workers, automations) are not.

## Commands

Dates are `YYYY-MM-DD` in the server's time zone; `--to` is the last day
included. A session belongs to the range it starts in.

- `bb thread-summaries sessions --from … [--to …] [--json]`
- `bb thread-summaries threads --from … [--to …] [--project ID]... [--json]`:
  the threads with activity in those sessions.
- `bb thread-summaries get --from … [--to …] (--thread ID... | --project ID...)
  [--write] [--json]`: their summaries and briefs. `--write` first writes the
  missing and stale ones, which can take a long time for many threads.
- `bb thread-summaries status`: the model, what is stored, and the tokens, list
  cost and weekly usage of the calls made.

## RPC

`stretchLines`, `dayNotes`, `dayEntries`, `summaries`, `ensure` and `awaitRun`, documented on
`ThreadSummariesRpc` in `thread-summaries-core`.

## Settings

The model (Haiku by default), its effort level, the model that groups stretches
into time entries (Sonnet by default, at low effort, because the user waits for
it), the path of the `claude` CLI,
and how many threads are written at once. The CLI must be installed and logged
in on the machine that runs the bb server.

## Development

`npm test`, and `npm run reload` to build and reload the installed plugin.
