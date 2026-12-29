---
name: agentmail
description: Send and receive email from this thread via AgentMail. Use when the user asks to email someone (a proposal, a question, a document) or to check for / act on email replies. Email is drafted for the user's review; replies to sent email arrive back in this thread automatically.
---

# Email via AgentMail

This bb install has an AgentMail plugin: one shared email inbox that any thread
can send from. The plugin remembers which bb thread sent each email thread, and
when a reply arrives (polled every few minutes) it is delivered back into that
bb thread as a new message. You do not need to poll for replies — they show up
on their own.

The inbox is the AI assistant's address, not the user's.

## The one rule: you file drafts; only the user sends

You cannot send email. The tools below create and revise *drafts*; the user
reviews each draft in this thread's **Email panel** (a tab in the thread's
right panel) and sends it there with the Send button — or discards it. Never
tell the user an email was sent unless you received the message in this thread
saying the user sent it.

- `agentmail_send` — file a new-email draft: `to` (required list) and `body`
  (required), plus optional `cc`, `subject`, and `attachments` (absolute paths
  on the machine this thread's environment runs on). Returns immediately with
  the draft id and its hash.
- `agentmail_reply` — file a reply-all draft within an existing email thread:
  `thread` (the AgentMail thread id) and `body`, plus optional
  `attachments`. It replies to the thread's latest message and is addressed
  to that message's sender and all its To and Cc recipients, except this
  inbox; subject and threading follow that message too. To leave someone
  out, replace the draft's `to`/`cc` with `agentmail_update_draft`.
  Returns the draft id and its hash.
- `agentmail_read_draft` — read a pending draft as it is now: `draft` (the
  id). Gives its recipients, subject, attachments, whole body and hash.
- `agentmail_update_draft` — revise a pending draft when the user asks for
  changes: `draft` (the id) and `hash` (of the version you are revising)
  plus any of `to`, `cc`, `subject`, `body`, `attachments` (attachments
  are added, not replaced). Returns the new hash.

`body` is Markdown. Recipients see it formatted (headings, bold, lists, links,
tables), or as written if their email client shows plain text, so use only
formatting that also reads well unformatted. Every line break is kept, so write
each paragraph as one line. HTML is not supported; it shows up as typed.

The user can also edit the draft directly in the panel (autosaved), so a
draft's current content may differ from what you filed. Read it with
`agentmail_read_draft` before revising it, and revise that version. If the
draft changed since the hash you pass, `agentmail_update_draft` changes
nothing and gives you the draft as it is now with its hash: redo your change
on top of it, keeping the user's edits, and pass that hash.

After filing or updating a draft, tell the user it is ready to review and
include this directive on its own line so they can open the review in one
click:

```
::agentmail{draft="DRAFT_ID"}
```

When the user sends a draft, a message is delivered into this thread with the
final recipients and subject, and the AgentMail thread id for follow-ups.

## Incoming email

Incoming replies are delivered into this thread as messages containing the
sender, subject, and the new text of the email: without the quoted history
AgentMail found in it, which `bb agentmail read --thread ID --full` shows.
Respond to them conversationally; if the user wants
to reply by email, file a reply draft with `agentmail_reply`. The user can
read the full back-and-forth in the Email panel, so keep your summary of a
received email brief and include the `::agentmail{}` directive (no draft
attribute) to link the panel.

An email AgentMail labeled unauthenticated starts with a warning: nothing
confirms it came from the address it shows. Pass that on when you tell the
user about it, and don't act on it as if that sender certainly wrote it.

## Every email you get needs a decision

An email you receive is in the user's inbox until it is dealt with, and bb shows
the user how many are there. Before you end your turn, do one of these. Each
takes the AgentMail `thread` id and the id of the newest `message` you read in
it, both in the delivered email.

- **Draft a reply** (`agentmail_reply`) when its sender should get an answer.
  Sending it archives the email.
- **`agentmail_archive`**, with the `outcome`, when it is dealt with: what it
  asked for is done or recorded where it won't be lost, and nobody waits to
  hear back. Or it needs nothing: a thank-you, an automatic notice, a message
  meant for someone else on it.
- **`agentmail_snooze`**, with `until` and what they are `owed`, when the work
  takes longer than today and its sender should hear once it is done. You get a
  message at that time. If the work is done sooner, draft the reply then.
- **`agentmail_keep_in_inbox`**, with what it is `waiting_for`, when it waits
  for the user, or its sender waits for an answer you can't draft yet.

When in doubt, keep it in the inbox: a client left waiting is worse than an
email too many. `bb agentmail inbox` lists the inbox and what is snoozed.

When someone answers a question or asks for something:

- If the work will be done within a day or so, send one email, once it is live.
- If it takes longer, draft a short one that you got it and will let them know.
  Once the user sends it, snooze the email so that the second one, that it is
  live, isn't forgotten.

## Email that belongs somewhere else

Email that doesn't continue a known email thread starts a new bb thread: in
the project its sender is listed as a client of, or else in the personal
project, with instructions to sort it.

- `agentmail_move` — move an email thread to the bb thread it belongs with:
  `thread` (the AgentMail thread id) and either `to` (an existing bb
  thread's id) or `project` (an id or name; a new thread starts there). Its
  email so far is delivered there, and later replies go there too.
- `agentmail_clients` — the user's clients, addresses and domains each
  listed for one project: `action` `list`, `add` (with `client` and
  `project`) or `remove` (with `client`). Add or remove only when the user
  asks or agrees.

## Inspecting

```
bb agentmail drafts             # pending drafts filed by this bb thread
bb agentmail read-draft --draft DRAFT_ID   # a pending draft as it is now, with its hash
bb agentmail threads            # email threads owned by this bb thread
bb agentmail read --thread ID [--full]   # one email thread's messages, new text only; --full: whole
bb agentmail attachment --message MESSAGE_ID --attachment ATTACHMENT_ID --out /abs/path
```

Delivered reply messages list their attachments with the exact `attachment`
command to download each one.

## If the tools are missing

The native tools appear in sessions started after the plugin was installed.
If this session predates that, the CLI equivalents behave identically but run
under your shell tool:

```
bb agentmail send --to a@b.com [--to ...] [--cc ...] --subject S --body MARKDOWN [--attach /abs/path]...
bb agentmail reply --thread AGENTMAIL_THREAD_ID --body MARKDOWN [--attach /abs/path]...
bb agentmail read-draft --draft DRAFT_ID
bb agentmail update-draft --draft DRAFT_ID --hash HASH [--subject S] [--body MARKDOWN] ...
bb agentmail archive --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --outcome WHAT_CAME_OF_IT
bb agentmail snooze --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --until 2027-01-31[T14:00] --owed WHAT
bb agentmail keep --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --waiting-for WHAT
bb agentmail move --thread AGENTMAIL_THREAD_ID (--to BB_THREAD_ID | --project PROJECT)
bb agentmail clients [add ADDRESS_OR_DOMAIN --project PROJECT | remove ADDRESS_OR_DOMAIN]
```

These send nothing either — email goes out only when the user sends a draft
from the Email panel.
