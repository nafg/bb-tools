# bb-plugin-billing

A [bb](https://github.com/get-bb/bb) plugin that bills thread time to
[Zoho Books](https://www.zoho.com/books/). The activity-recorder plugin
records when a thread had your attention; this plugin turns that into Zoho
time entries after your review, and shows what each client has not paid for.

Written in Scala.js: bb loads the linked ES module (`server.js`) as the
backend, and `app.tsx` is a thin React shell over the linked frontend
(`app-core.cjs`).

## Layout

- `billing-core/` — pure logic, cross-built for the JVM and JS: splitting
  intervals at local midnight, who has each recorded instant (`Books`),
  shared-time stretches and decisions, mapping inheritance, submission plans,
  window subdivision, and the Zoho entry arithmetic (rounding, `HH:mm`, notes).
- `billing-core-test/` — munit tests for the pure logic (JVM and Scala.js).
- `billing-test/` — munit tests of sending and undoing: the whole server in a fake bb, with a fake Zoho.
- `billing/` — plugin backend: settings, the Zoho REST client, the SQLite
  store of decisions and pushed entries, the activity-recorder bridge, thread
  metadata access, the RPC, and the `bb billing` CLI.
- `billing-app/` — frontend (scalajs-react): the Billing page (to bill,
  sessions, clients, projects), the per-thread Billing panel, the
  confirmation form an agent's send opens, and the shared stretches an
  agent's message shows.
- `app.tsx` — registers the page (`navPanel`), the thread panel, the
  confirmation form (`pendingInteraction`) and the `billing-shared` message
  directive.

## Build and install

Requires [bleep](https://bleep.build) to build; the built plugin is plain
JavaScript.

```sh
npm run build          # bleep link + copy server.js and app-core.cjs
bb plugin install .    # register this directory as a path plugin
```

After changing Scala sources: `npm run reload`.

## Settings

- **Zoho OAuth client id / client secret / organization id / refresh
  token** — a Zoho OAuth client with the `ZohoBooks.fullaccess.all` scope
  and a refresh token issued to it. Secrets stay on the server.
- **Billing increment (minutes)** — a day's time for a Zoho project and task is
  rounded up to a multiple of this (default 1), once, however many sends and
  threads it goes out in: each send bills what is left of the rounded total, or
  nothing, in which case it makes no Zoho entry. The review shows exact minutes.

## How time is attributed

A thread's time goes to a Zoho project and task decided in this order:

1. The thread's own choice, kept in its `billing` metadata namespace as
   `{ "zoho": { projectId, projectName, taskId, taskName, customerId,
   customerName } }`. `{ "zoho": null }` means "not client work" and stops
   the search.
2. The nearest ancestor thread's choice.
3. The bb project's default: on the Billing page's **Projects** tab each bb
   project lists the Zoho projects its threads may bill to, each with a
   default task. A bb project with exactly one Zoho project bills every
   thread of it there unless the thread says otherwise.

A thread with none of these is not client work. Choose for a thread on the
Billing page's thread list, in the thread's own **Billing**
panel, or with `bb billing assign --project <name|id> --task <name|id>`.

## Billing a thread

The state is the set of **submissions**. Each records exactly the time (spans
of a thread's recording) it sent to Zoho, or deliberately did not bill, plus
the Zoho entry it created. "Unbilled" is the recording minus every
submission's spans and minus what was left out. A draft is a set of
stretches, ticked on the page or named by key on the CLI, of a thread and the
subthreads under it that bill to the same place.
"Settle without billing" records the draft as a submission without entries.

Every recorded instant has exactly one holder (`Ownership` in
`billing-core`): a thread it was sent for, a thread it is still to be billed
for, nobody, or nobody yet, when it is shared and undecided. What was sent
stands, whatever is decided later. `Books.of` works this out from the
recording, the submissions, the decisions and what was left out, and every
screen, price and send reads the books it returns. So time given to a thread
stays that thread's when the other thread's time is sent, and no instant can
be billed twice.
Any submission can be
undone, in any order: its Zoho entries are deleted and its stretches are
unbilled again; nothing else changes. An undo that fails part way keeps the
submission with the entries still in Zoho; undoing it again deletes those.
A send Zoho refuses outright records nothing. When Zoho's answer is lost, so
that it may have an entry, the stretches stay billed until you look and undo:
offering them again could bill the client twice.

Requests that change what is billed (sends, undos, shared-time decisions,
left-out stretches, where a thread bills) run one at a time, whether they come
from the page, the CLI or an agent, so each works from every change made
before it: two sends of the same stretches cannot both reach Zoho.

The **To bill** tab is one list: every thread with recorded time as a tree by
bb project, with its "Bill to" choice, its account (unbilled time, what
submissions already cover, what is left out) and its standing (`Standing` in
`billing-core`): not client work, nothing recorded, open and unbilled, open
and partly billed, archived and to settle, or settled. An archived client
thread with unbilled time needs a decision (archiving a parent archives its
subthreads too) and is marked so. "Bill in Sessions →" on a row opens the
**Sessions** tab at the session where the thread's unbilled time begins.

The **Sessions** tab is where time is billed. A session is a run of attention
with no gap of two hours; the tab shows one at a time, oldest with time to
bill first, as a box per thread down a shared time axis. One line above it
moves between sessions: to the previous or next with time to bill, to the
one just before or after, or, under "Go to a day…", to any recorded session
from a month calendar that shows each day's time left to bill. The line
also says how much is left to bill over everything recorded. The open
session is in the page's address, so a reload keeps it.

- **Every stretch, with its state.** Each stretch is in exactly one state
  (`StretchState` in `billing-core`): unbilled, in Zoho by hand (the agent ran
  the Zoho timer over it), left out (struck out by you), sent, settled, or
  given away (a shared-stretch decision gave it to another thread or to
  nobody). One that kept only part of its time says so ("5s of 4m"), and
  every total counts only what was kept. Nothing leaves the screen when it is sent or left out: its mark
  changes.
- **A draft is the ticked stretches.** Click a stretch to tick or untick it;
  "leave out" strikes a stretch out of every send until "put back". A line
  that stays in view says how much is ticked, and each column is headed by the
  time its threads have left to bill, shared time still to decide apart. A
  mark that stands for several short stretches shows ◪ when only some are
  ticked. "Bill in Zoho…" there opens a
  dialog in which a model has grouped the ticked stretches into Zoho
  entries, one per piece of work (`dayEntries` in
  `bb-plugin-thread-summaries`), each with its time and its notes, which can
  be edited (and must be, if they are longer than the 500 characters Zoho
  takes); confirming sends exactly those. Each entry is a submission of
  its own, so each can be undone alone; the day is still rounded up once.
  Work of under a minute goes in the day's entry it has most to do with, or
  failing that the nearest in time, whose notes then say what it was too.
  "Settle without billing" marks the ticked stretches done instead. What was
  sent or settled shows as such at once.
- **Lines.** Until it has a line, a stretch shows your first message in it.
  Opening a session has the thread-summaries plugin
  (`bb-plugin-thread-summaries`, which must be installed) write a line for
  each of its unbilled client stretches without one, from its summary of what
  happened in the thread, agent work the stretch set going included. Unbilled
  client stretches also get their lines, unasked, when their session closes,
  and one still without a line gets it when its entries are prepared. The run
  can take minutes, so the request only starts it; the plugin publishes a
  `BillingEvent` on the "billing" realtime channel when it ends, and the
  screen reloads or says why it failed. Long stretches are cut at your own
  messages into pieces of about an hour; lines are cached per stretch. An
  agent's send, and `bb billing send`, still make one entry a day, with one
  paragraph written from that day's lines.
- **Shared time to settle**: a stretch when two or more threads were open at
  once, cut anew whenever the set of open threads changes. Time you spent
  speaking to one thread is never shared: the activity recorder gives it to
  that thread alone (from 2026-11-19 on; see its README). Every stretch
  involving a client thread needs a choice before sending. Clicking one opens
  its whole area of shared time (shared stretches no more than five minutes
  apart) as one timeline: a column per thread showing, to the second, when it
  was on screen, when you spoke, wrote or listened, and each thread's signals
  on either side that bridged its gap across a stretch. Each shared stretch is
  a band across it; a click in a thread's column inside a band gives the
  stretch to that thread, and the band's edge offers nobody or a split. What
  you said and typed stands out over what only suggests where you were. A bar
  shows how many of the session's stretches are decided, and once an area has
  none left, a button goes on to the next that has.
  A split always says who gets what its minutes leave, so no time goes to
  nobody unnoticed. A decision is kept as the exact moments each thread got,
  chosen when it is made, so a later send or recording never moves them. "Give each to its only client thread" decides every
  stretch that has exactly one.
  A decision says how the stretch was divided on the screen it was made on.
  If it has been divided otherwise since, say on another screen, the decision
  is refused and the screen reads it again, so a screen that is out of date
  never undoes a later decision.
- **Shared time in a message**: an agent that writes
  `::billing-shared{thread="<thread id>"}` on a line of its reply (without
  `thread`, the thread the message is in) shows there the shared stretches
  that thread's unbilled time, and that of the threads under it that bill with
  it, waits on: how many and how long, and "Decide them here", which opens
  each area of them in turn on the same timeline as above. The timeline there
  shows only those stretches, with a column for each thread they share, not
  the session's other stretches; and it widens past the conversation's
  column, up to where bb's side panel would be, so the columns fit side by
  side. It reads them again
  whenever billing changes while it is on screen, and when it comes back on
  screen; once none is left it says the thread's time can be billed. Wrap-up
  shows it when a thread cannot be billed until its shared time is decided.
- **Already in Zoho on these dates, not from bb**: Zoho's own entries on the
  days of a send, for checking against double billing.

The **Clients** tab shows what is worked and not paid for, a row per client
(`Outstanding` in `billing-core`), those with the most time waiting on you
first. Each row keeps two things apart:

- **Yours to do**: shared time to decide, time to send, time in Zoho that you
  invoice by hand, and draft invoices to send. "Decide" opens the first such
  stretch in the Sessions tab. "Send" opens the same confirmation the Sessions
  tab does. The page makes no invoices: "Invoice" shows the time to put on one.
- **On its way**: time in Zoho that a recurring invoice will bill, with the day
  it will, and invoices sent and not paid, overdue ones marked.

Hours are also in dollars, at the rate of their Zoho project or task. The money
is worked out from exact time and rounded only to be shown. Time to send is
exact, so its entries can come to a little more once each day is rounded up.
Time with no one rate (a project billed at its workers' rates, or any while Zoho
cannot be read) is shown without dollars. A stretch two clients share is under
both.

A row opens to the days, entries and invoices behind it, and to the client's
**history**: every send and settle, newest first, for all time or a range of
days. Any can be undone, in any order. What was sent in the range can be copied
as text for an email.

Time in threads nobody has said are client work or not is a row of its own,
which opens to those threads, each with its "Bill to" choice. A bb project that
bills to no Zoho project yet can be given one there, or marked as not client
work. Folded below the rows are what is over a year old, with its totals (it is
in none of the others), and the other clients that something was sent for.

Zoho is read each time the tab opens; when it cannot be, the tab says so
instead of showing none. `bb billing clients` and the `billing_clients` tool
print the same, without the history; `bb billing submissions` and `bb billing
report` print that.

Without the activity-recorder plugin, the page says so and nothing can be
sent. The recorder's intervals are read through its own `activity-core`
parser: output it cannot read is shown as an error, never as lower totals.
When the recorder reports its speech feed as stale, or as having lost spans
converse discarded before they were synced, the page says that too.

## From an agent

Everything on the page is also a `bb billing` command, documented for agents
in the plugin's skill: `status`, `pending`, `threads`, `plan`, `exclude`,
`include`, `settle`, `settle-all`, `unsettle`, `notes`, `send`, `skip`,
`undo`, `audit`, `submissions`, `assign`, `unbillable`, `clear`, `mapping`,
`projects`, `project-zoho`, `project-unbillable`, `clients`, and `report`.
Sending from an agent goes through the `billing_send_thread` tool: it shows the plan in the thread's composer
and writes to Zoho only when the user confirms there. An agent shows the user the shared time a thread waits on,
to decide in the thread, with the `billing-shared` directive (above).

Every send, from the page, the CLI or an agent, carries what was confirmed:
where the time goes, and for each entry the exact time, the billed minutes and
the notes. That is all it can send. It is refused when some of that time can
no longer be billed, or would come to other minutes.
The page's confirmation states the minutes Zoho will receive.

Why it is this way, and what was turned down: [docs/decisions.md](docs/decisions.md).
