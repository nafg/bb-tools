# bb-plugin-agentmail

A [bb](https://github.com/get-bb/bb) plugin that gives agent threads email via
[AgentMail](https://agentmail.to): any thread can send email with the
`agentmail_send` native tool (or `bb agentmail send`), the plugin records
which bb thread owns which email thread, and when a reply arrives it is
delivered back into that thread. Inbound email with no known thread spawns a
new thread in the personal project.

Written in Scala.js: bb loads the linked ES module (`server.js`) directly as
the plugin backend — no TypeScript shim. `facades.scala` declares the small
slice of the bb plugin API the plugin uses; regenerate the authoritative
declarations with `bb plugin types` (`types/bb-plugin-sdk.d.ts`, gitignored).

## Build and install

Requires [bleep](https://bleep.build) (only for building; the built plugin is
plain JavaScript).

```sh
npm install            # markdown-it, which server.js imports
npm run build          # bleep link + copy the linked JS to ./server.js
bb plugin install .    # register this directory as a path plugin
```

Then set the **AgentMail API key** and **inbox address** in bb Settings →
Plugins → AgentMail, and your own email addresses, and reload the plugin. Mail arriving from configuration
time onward is processed; older mail is ignored.

After changing Scala sources: `npm run build && bb plugin reload agentmail`.

## Sending and review

Agents can't send email. The `agentmail_send` and `agentmail_reply` tools file
a draft, which the user reviews, edits and sends (or discards) in the thread's
Email panel. The thread gets a message when the user sends it.

A reply draft shows the message it answers, and its conversation on request,
even when that email thread belongs to another bb thread. It says so when
later messages have come in. Its To and Cc can be edited like a new email's,
and the addresses from earlier in the conversation that it leaves off are
listed, each with a button to Cc it.

The panel lists an email thread's messages oldest first, with the newest open
and the rest folded to a line each. A message shows only what is new in it:
the quoted history AgentMail found, and the signature where it is marked
(Gmail's, Thunderbird's and Outlook's signature blocks, a `-- ` line, or
AgentMail's footer), each open on request.

A draft's body is Markdown. The email carries it twice: as written, for email
clients that show plain text, and as HTML rendered from it. Line breaks are
kept, and HTML in the body is escaped. The server renders the HTML on every
save, so the panel's preview is the HTML that will be sent.

A draft may also have HTML that doesn't come from its text, such as one written
in the AgentMail console. The panel keeps that HTML, with the text read-only,
until the user chooses to edit the text and replace it. A draft with no HTML
goes out as plain text unless its body is edited.

The user may edit a draft in the panel after an agent filed it. An agent
reads a pending draft as it is now with `bb agentmail read-draft` (the
`agentmail_read_draft` tool): its recipients, subject, attachments, body, and
a hash of all of them and the HTML version. Filing, reading and revising a
draft each return its hash, and revising one requires the hash of the version
the agent revised. When the draft no longer has that hash, because the user
edited it since, nothing is changed, and the refusal gives the draft as it is
now with its hash, so the agent redoes its change on top of the user's
version instead of overwriting it. The plugin checks the hash and then saves,
and AgentMail has no conditional update, so an edit the user saves in the
moment between the two can still be overwritten.

An agent links a draft in chat with `::agentmail{draft="DRAFT_ID"}`. The card
shows the draft's recipients, subject and opening text, or that it was sent or
discarded, and opens the Email panel of the thread that filed it beside the
current thread, so a parent thread relaying a subthread's draft can review and
send it in place.

## The inbox

An email from someone else puts its email thread in the user's inbox. The
**Email** entry in bb's navigation counts the inbox: in the warning color, and
in the critical color once an email has been there a day. An email thread
leaves the inbox in one of two ways, and a new message from someone else always
brings it back:

- **Archived**: it is dealt with. The user archives it on the Email page, an
  agent with `agentmail_archive`, saying what came of it. Sending a reply
  archives it too, from this inbox or from one of the addresses set in **Your
  own email addresses**, when this inbox gets a copy.
- **Snoozed**, by an agent with `agentmail_snooze`: the work takes longer, and
  the sender is owed something once it is done. The agent gives a time, a week
  off at most, and what they are owed. The poll that checks for new mail also
  ends the snoozes that are due: the email goes back to the inbox with that
  note, and its bb thread gets a message to act on it. A snooze ends early when
  a reply is drafted or its bb thread is archived. An email can be snoozed twice
  until either side writes again.

The agent that gets an email has to decide about it before its turn ends:
archive it, snooze it, draft a reply, or say what it is waiting for with
`agentmail_keep_in_inbox`. If it does none of these, the plugin asks it to, up
to three times, unless the user stopped the turn. An email left in the inbox is
asked about again when a turn ends more than a day later. A decision names the
message it was made about, and is refused if a newer one came in.

An email that can't be delivered to a bb thread is in the inbox all the same.

The Email page lists the inbox, other drafts that were never sent, what is
snoozed, and what was archived last, each with what was noted about it and the
bb thread it belongs to. Picking an email thread shows its conversation and the
replies drafted in it, to edit and send there. The plugin also puts the labels
`archived` and `snoozed` on email threads in AgentMail; changing them there
changes nothing here.

## Commands

```
bb agentmail send --to a@b.com [--to ...] [--cc ...] --subject S --body MARKDOWN [--attach /abs/path]...
bb agentmail reply --thread AGENTMAIL_THREAD_ID --body MARKDOWN [--attach /abs/path]...
bb agentmail read-draft --draft DRAFT_ID
bb agentmail update-draft --draft DRAFT_ID --hash HASH [--to ...] [--cc ...] [--subject S] [--body MARKDOWN] [--attach /abs/path]...
bb agentmail drafts [--all]
bb agentmail threads [--all]
bb agentmail read --thread AGENTMAIL_THREAD_ID [--full]
bb agentmail attachment --message MESSAGE_ID --attachment ATTACHMENT_ID --out /abs/path
bb agentmail inbox
bb agentmail archive --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --outcome WHAT_CAME_OF_IT
bb agentmail snooze --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --until 2027-01-31[T14:00] --owed WHAT
bb agentmail keep --thread AGENTMAIL_THREAD_ID --message MESSAGE_ID --waiting-for WHAT
bb agentmail move --thread AGENTMAIL_THREAD_ID (--to BB_THREAD_ID | --project PROJECT)
bb agentmail clients [add ADDRESS_OR_DOMAIN --project PROJECT | remove ADDRESS_OR_DOMAIN]
bb agentmail poll
```

Attachment paths are read from (and downloads written to) the machine the
invoking thread's environment runs on, via bb's files API.

## How replies come back

A background schedule polls the inbox (interval configurable in settings,
default 5 minutes). New inbound messages are matched by AgentMail thread id to
the bb thread that started the email thread and injected there as a message;
if that bb thread is archived it is unarchived first. The message holds the
email's new text: without the quoted history AgentMail found in it, when it
found any. `bb agentmail read` shows each message the same way, and whole with
`--full`. Delivery is idempotent
(delivered message ids are recorded in the plugin's SQLite database).

A bb thread whose environment is gone (destroyed, or never attached) can't
take messages. When bb refuses a message for that reason, the message starts a
new thread in that thread's project instead, saying why, and the new thread
owns all the old one's email threads from then on. If that thread was
archived, it is unarchived first like any other, before bb refuses the
message, and it stays unarchived.

AgentMail labels a message `unauthenticated` when nothing proves it came from
its sender's domain (no SPF, DKIM or DMARC passed), as with mail from a domain
that sets none of them up. Such a message is delivered too, starting with a
warning that its sender could be faked and AgentMail's SPF, DKIM and DMARC
results. `bb agentmail read` and the Email panel show the warning on it too;
folded in the panel, it is marked ⚠. AgentMail lists these messages only to an API key with the
`label_unauthenticated_read` permission; with a key that lacks it, they are
left out without an error and never delivered.

AgentMail threads a reply by its `In-Reply-To`/`References` headers. Some
replies have neither: ticket systems (Telvendor's answers from
`tech@tickets.telvendor.example` with `Ticket #N:` before the original subject), and
some mail sent with a `Re:` subject. Each one lands in a new AgentMail thread.
For a message in an email thread the plugin doesn't know, it looks for a known
email thread that meets both of these:

- the known thread's subject appears word for word within the message's
  subject, ignoring case, punctuation and leading `Re:`/`Fwd:`. The known
  subject must have at least three words.
- the sender's domain is the domain of an address that thread corresponded
  with, or a subdomain or parent of it.

The message goes to the bb thread of the match with the longest subject, then
the most recent, and says why it was matched there. Its AgentMail thread is
recorded for that bb thread, so later messages in it are matched by id.

## Email that starts a conversation

A message that matches no known email thread starts a new bb thread, and the
email thread belongs to it from then on. Where that thread starts depends on
the user's list of clients (`bb agentmail clients`, or the `agentmail_clients`
tool): addresses and domains,
each listed as a client of one project. A domain covers its subdomains, and a
listed address outranks its domain.

- If the sender is listed, the thread starts in the sender's project. If the
  sender isn't, but the message's other addresses (To, Cc, Reply-To) that are
  listed are all clients of one project, it starts there; this covers the user
  copying the agent inbox on a conversation with a client.
- Otherwise it starts in the personal project, asked first to sort the email:
  move it to the existing bb thread it continues, or to a new thread in the
  project it is new work for (then asking the user whether to list the
  sender as that project's client), or ask the user.

`bb agentmail move` (the `agentmail_move` tool) moves an email thread to
another bb thread (`--to`) or to a new thread in a project (`--project`, an id
or name). The email received so
far is delivered there, and later messages in the email thread go there too.

The matching rules and the draft hash are in `agentmail-core` (tested on the JVM and under
Scala.js with `npm test`).
