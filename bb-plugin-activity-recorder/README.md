# bb-plugin-activity-recorder

Records when you give each bb thread attention, and serves per-thread
activity intervals to other plugins over RPC. It knows nothing about goals,
clients, or billing; those are other plugins' concerns.

## What it records

Raw signals, one row each. The recorder never deletes them, but it can
only keep what it managed to pull: converse expires its spans after 90
days, so a stretch in which the recorder was off or its sync failing for
longer than that loses that voice time, and `status` then reports `lost`
with the converse sequences concerned.

- `speech` and `playback`: you spoke to the thread, or its reply was read
  aloud. Pulled from the converse plugin's `activitySpans` RPC once a minute.
  Without converse, or before it serves that method, the status reports it
  unavailable and the rest keeps working.
- `message`: you sent the thread a typed message. Messages sent by agents,
  by bb, by automations ("[bb ..." prefix) or by plugins (`originPluginId`,
  or a plan-progress reminder from before bb stamped it) are not recorded.
  Neither is the request that starts a hidden thread, a thread that an
  agent spawned (one that started while its parent was running a command
  containing `thread spawn`), or a thread that agentmail, automations or
  slopcop started by themselves (`PluginThreads` in `activity-core`; since
  November 2026 bb marks every plugin's with `originPluginId` anyway). An
  agent's spawn made any other way, such as inside a script, can't be told
  from yours and is recorded.
- `turn`: the thread's agent ran a turn. It is the agent's time, so on its
  own it is not yours; a turn you waited on counts as yours (see Intervals).
- `view`: the thread's pane was focused, the page visible and focused, and
  you had given input within the last 5 minutes. Reported by the frontend
  every 30 seconds while that holds.

Messages and turns come from bb's thread event log, including everything
from before the plugin was installed: on load it reads every thread once, and
then follows new events as they arrive.

Each thread's composer shows the thread's attention today as a timer in its
bottom row. It runs, with a red dot, while that thread's pane is being viewed
and counting; it stands still otherwise, and re-reads the recorder's total
every minute. Where the row is tight it shows minutes only, and where even
that would cut off the model name or anything else in the row it hides.

## Intervals

Per thread, signals no further apart than the gap setting (5 minutes by
default) join into one interval; a longer gap counts as nothing. Intervals of
different threads overlap, except where speaking claims the time (below). A
lone typed message is a zero-length interval. The derivation happens at read
time, so changing the gap changes history.

From the rules' start on (2026-11-19 by default), your attention is read by
two more rules; what was recorded and billed before then reads as it did:

- **Agent turns you waited on count.** A turn you set going (directly or
  through a thread working for you), no longer than the wait cap (10 minutes
  by default), after which you came back to its thread within the gap. A wait
  that short is not worth switching to something else for, so it is still
  your time; a longer turn is, so none of it counts. A waited turn joins your
  own signals by the gap rule like any other.
- **Speaking to a thread claims that time.** While you speak to one thread,
  no other thread has that time, whatever its own signals say (a focused
  pane you scroll while talking, say). Where you spoke to both, each keeps
  it. A reply read aloud claims nothing.

These apply to readings of attention, the default kinds; asking for `turn`
explicitly gives every turn, and other kinds are merged by the gap rule
alone.

## Reading hours off

```sh
bb activity-recorder summary                      # today
bb activity-recorder summary --date 2026-10-17
bb activity-recorder summary --week               # Monday to Sunday of this week
bb activity-recorder summary --week --week-start sunday   # Sunday to Saturday, as billing counts it
bb activity-recorder summary --from 2026-10-13 --to 2026-10-17
```

Each thread's attention, most time first, with its title, and a total that
counts parallel threads in full. Dates are the bb server's local days, and
a week runs Monday to Sunday unless `--week-start sunday` says otherwise.
Threads touched by a message but with no measured time are counted
separately; `--touched` lists them, `--json` gives the same as data.

## RPC

See `ActivityRecorderRpc` in `activity-core` for the contract: `intervals`,
`signals`, and `status`, under plugin id `activity-recorder`, registered as
discoverable. `ActivityJson` decodes the responses.

## Layout

- `activity-core/` — shared, cross-built: signal and interval types, the
  gap rule, and the JSON shapes.
- `activity-core-test/` — munit tests for the gap rule (JVM and Scala.js).
- `activity/` — plugin backend (Scala.js): store, ingestion, RPCs.
- `activity-app/` — frontend core (Scala.js): the view tracker.
- `app.tsx` — thin React shell mounting one probe per thread pane.

## Build and install

```sh
npm install
npm run build          # bleep-links server.js and app-core.cjs
bb plugin install .    # from this directory
```

## Settings

- **gapMs** — the gap threshold in milliseconds (default `300000`).
- **staleAfterMs** — `status` reports the converse sync as stale when its
  newest span is older than this (default `86400000`, one day).
- **waitCapMs** — the longest agent turn that counts as your time when you
  waited on it (default `600000`, 10 minutes).
- **rulesSinceMs** — the waited-turn and speaking rules apply from this
  instant on (default `1795064400000`, 2026-11-19 00:00 in New York).
