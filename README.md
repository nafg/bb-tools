# bb-tools

Tools around [bb](https://github.com/get-bb/bb).

- `bb-plugin-activity-recorder/` — bb plugin (written in Scala.js) that records
  when you give each thread attention (speech, replies read aloud, typed
  messages, a focused pane), serves per-thread activity intervals over RPC, and
  prints per-thread totals with `bb activity-recorder summary`.
- `bb-plugin-agentmail/` — bb plugin (written in Scala.js) that lets agent
  threads send email via [AgentMail](https://agentmail.to) and routes replies
  back into the thread that sent them.
- `bb-plugin-billing/` — bb plugin (written in Scala.js) that bills recorded
  thread attention to Zoho Books: map threads to projects and tasks, review
  each week's time and overlaps, push time entries, and report per client.
- `bb-plugin-converse/` — bb plugin (written in Scala.js) for two-way voice
  conversations with agent threads: continuous listening with VAD,
  transcription into the thread, and spoken replies with barge-in.
- `bb-plugin-review/` — bb plugin (written in Scala.js) that makes reviewing a
  thread's commits quick: agents commit through a tool that divides the change
  into ideas, other models check each commit before it is made, and each commit
  gets a page with linked code and notes, on which each part is approved or gets a concern.
- `bb-plugin-subscriptions/` — bb plugin (written in Scala.js) that lets a
  thread subscribe to event types of one subject, such as CI failing on a pull
  request, optionally filtered, and get a message when they happen. It stores
  and delivers; source plugins describe their event types and check the
  subjects. Threads are its own source.
- `bb-plugin-subscriptions-github/`, `bb-plugin-subscriptions-gitlab/` — subscription sources
  for GitHub pull requests and GitLab merge requests, branches and tags, read
  through `gh` and `glab`; their shared code is in `bb-plugin-subscriptions-forge-shared/`.
- `bb-plugin-subscriptions-maven-central/` — subscription source for Maven Central versions.
- `bb-plugin-subscriptions-local-git/` — subscription source for local git branches.
- `bb-plugin-thread-summaries/` — bb plugin (written in Scala.js) that writes
  what happened in each thread, session by session, with a short brief per
  thread that carries its context, and the lines billing puts on stretches.
- `bb-plugin-wbs/` — bb plugin (written in Scala.js) that renders `*.wbs.yaml`
  work-breakdown estimates as a tree table with totals, in the file panel and
  via `bb wbs html`.
- `bb-plugin-facades/` — shared Scala.js facades for the bb plugin API, and
  small helpers every plugin backend needs (reading loosely typed values,
  Standard Schema values for RPC contracts, a one-in-flight coalescer), for
  this repo's plugins to depend on.

All Scala projects build from the single Bleep build at the repo root.
