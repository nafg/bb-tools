# Product decisions and what was turned down

Why the plugin is the way it is, where the code and README cannot say it. Decisions are Naftoli's, relayed through the
parent design thread; dates are 2026.

## Settled

- **Nothing is written to Zoho in tests.** The tests of sending run the whole server against a fake
  Zoho that refuses, breaks off or never answers. The first real send is the user's own reviewed one (Oct 2026).
  Backdated entries (`log_date` in the past) were never spiked on purpose; they work in practice: entries dated Oct 8
  were created on Oct 26.
- **Credentials are plugin settings** (client id, secret, organization id, refresh token) entered by the user. No OAuth
  consent flow, and no reading of the older timer tool's token cache or config.
- **Exact minutes are stored and shown.** One billing-increment setting (default 1 minute) is applied only when the
  entries are built for sending.
- **Time is rounded up once per Zoho project, task and day** (Dec 2026), not once per send. Billing a client more than
  the work recorded is not acceptable, so the rounding must not grow with how many sends or threads a day went out in.
- **Each recorded instant has one holder, worked out in one place** (Dec 2026). Shared time used to be a fraction worked
  out beside the recording, in several places, and a send claimed whole stretches. So time given to one thread vanished
  once the other thread's stretch was sent. Now `Books.of` divides the recording, a send records exactly the time it
  billed, and everything else is a view of that. A new number about time belongs there, not in a screen.
- **A decision keeps which moments each thread got, not how many minutes** (Dec 2026). Minutes had to be laid out over the
  stretch again after every send, and when a thread turned out to have been there alone for part of it, they no longer
  fit, and time already decided was open again. Moments are chosen once, when the decision is made (`Books.divide`).
- **A send names the exact time confirmed** (Dec 2026), not a moment or a set of stretches to work out again, so nothing
  recorded or decided meanwhile can get into it.
- **Time shared by two or more threads always needs a decision**, with one explicit action for "all to the one client
  thread". There is no implicit default. `turn` time (the agent running) is never requested from the recorder.
- **Archiving a thread is the moment to bill it, or to settle it without billing**, subthreads included. An open thread
  can be billed at any time. Billing is per thread, not per day. Each Zoho entry is a submission of
  its own, and has one date, so a stretch of work never spans two.
- **The user's own sends are deliberate.** A send, a cut ("up to here") or a strike-out is never described as a mistake
  on the page, the CLI or in reports.
- **Entry notes come from a model run in a hidden thread** on a model the user picks (see the summaries section of the
  README). The user will not supply an API key.
- **All of billing is doable by an agent**, but sending always waits for the user's confirmation in the thread.
- **The Sessions tab is where time is billed** (Nov 2026). The per-thread review screen was removed: its only
  remaining uses were editing entry notes, which moved to the Sessions tab, and seeing a thread's older time, which "Bill
  in Sessions →" on the To bill tab now opens. Shared time is decided on one timeline per area of overlap, by clicking
  in a thread's column, not through a list of choices.
- **The Clients tab is by who has to act next** (Dec 2026): what is the user's to do apart from what is on its way
  without them, with the clients that wait on the user most first. It used to be a table of stages, which showed what
  there was and not what to do about it. Dollars stand beside hours because invoices are in dollars.
- **Past sends and the client report are in the client's row** (Dec 2026), not tabs of their own: one place to see all
  of a client. That there is no longer one list on the page of every client's sends was accepted; `bb billing
  submissions` still prints it.
- **What is over a year old is folded away with its totals showing** (Dec 2026), so it neither hides the current work
  nor is forgotten. Time that Zoho will still invoice by itself is not old, whatever its age.

## Turned down

- **Making invoices from the Clients tab**, for now (Dec 2026). "Invoice" shows the time that needs one.

- **A setting for which attention kinds count** ("is view time too generous?"). The recorder's defaults were designed
  deliberately; the user does not want them re-argued.
- **A rule for divided attention**, for now (Dec 2026): one thread read aloud while another is read, say. An even split,
  the thread turned to next, and the whole of it for the thread prompted were all considered, and none is clearly right,
  so such time is decided by hand. The same hour is never billed to two clients.
- **A minimum per thread-day** to avoid tiny entries. The problem seen was an invoice made of one 3-minute entry, not
  the existence of a small entry.
- **Day-at-a-time review as the workflow.** Doing it daily "defeats the purpose"; the unit is the thread.
- **Subtracting hand-entered Zoho time by clock window.** Zoho entries carry a date and hours but no start or end, so
  there is nothing to subtract against. The plugin shows the evidence (the agent's timer calls and Zoho's own entries)
  and the user leaves stretches out.

## Worth knowing before sending

- A subthread of the October reconciliation reported that Zoho invoiced a 3-minute entry sent on Oct 19 as its own
  invoice line within days (INV-100, Oct 22). Treat a send as client-visible quickly. This is reported second-hand;
  whether it is Zoho's automatic invoicing for that organization is not verified here.
