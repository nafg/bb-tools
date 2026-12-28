# bb-plugin-subscriptions

A [bb](https://github.com/get-bb/bb) plugin that lets a thread subscribe to events and get a message when they happen.
It replaces agents' own polling loops, which ran in sandboxes, hit background-command time limits, and could mistake a
failed check for "not merged yet".

## What a subscription is

A subscription is to **event types** of one **subject**, optionally narrowed by **filters**. The shape follows
[CloudEvents](https://cloudevents.io/) and its draft Subscriptions API.

- Event types are named general to specific, as CloudEvents names its types: `github.pull_request.ci.failed` is a kind
  of `github.pull_request.ci`, which is a kind of `github.pull_request`. A subscription to a type includes every type
  below it.
- One type on each branch of the tree is a **kind of subject**, such as `github.pull_request`: every type below it
  happens to one subject of that kind, here one pull request. A subscription's types all belong to one kind, and its
  subject is written as that kind writes it: a URL, `group:artifact`, a thread id. The types decide which source reads
  the subject and how, so nothing has to guess from the subject's shape.
- A filter is keyed by an event type and tests the attributes of that type's events and those of the types below it,
  such as a comment's author or text. Its dialects are named after CloudEvents' filter dialects (`exact`, `prefix`,
  `suffix`, `all`, `any`, `not`), with `contains` and `exists` added. An attribute can hold several values, such as a
  list of files, and passes a test when one of them does.

| Source plugin | Kinds of subject |
|---|---|
| this plugin | `bb.thread`: a bb thread, by its id |
| `subscriptions-github` | `github.pull_request`, `github.branch`, `github.repository` |
| `subscriptions-gitlab` | `gitlab.merge_request`, `gitlab.branch`, `gitlab.repository` |
| `subscriptions-maven-central` | `maven_central.artifact` (`group:artifact`), `maven_central.version` (`group:artifact:version`) |
| `subscriptions-local-git` | `git.branch`: a local branch, `/absolute/path/to/repo#branch` |

`bb subscriptions types` lists every installed type, with how each kind of subject is written and which attributes
each type's events carry.

## Sources

This plugin stores subscriptions, polls them, retries and delivers messages. The checking is done by **source
plugins**, named `subscriptions-<source>`, which register three discoverable RPC methods (see `source/` and
`source-rpc/`):

- `subscriptionsEventTypes` gives the tree of types the source produces, under roots of its own (`github`,
  `maven_central`). A subscription goes to the source whose root its types are under.
- `subscriptionsResolve` reads a subject written for one of its kinds, and gives its canonical form and a label.
- `subscriptionsCheck` checks a subject against the state it returned last time, and returns the new state, the
  events since then, and whether the subject is finished. Each event has a type, the text that tells a subscriber
  about it, and attributes for filters. The state is opaque to this plugin.

Any plugin can become a source by registering them. This plugin is the source of `bb.thread` itself.

Written in Scala.js, like the other plugins in this repo. `source` holds the contract (event types, events, filters,
selections) and text helpers, `subscriptions-core` the thread source's logic and how messages are put together; both
are tested on the JVM and under Scala.js. `subscriptions-test` runs the plugin's polling and storage in a fake bb.

## Build and install

```sh
npm run build          # bleep link + copy the linked JS to ./server.js
npm test
bb plugin install .    # register this directory as a path plugin
```

After changing sources: `npm run reload`.

## How it works

- A bb schedule runs every minute in the bb server. For each active subscription it asks the subscription's source
  plugin to check the subject against the state recorded last time. Every 15th run asks sources to also read what they
  normally read only when something changed.
- Each subscriber is told the events its types and filters select, except those it caused itself (a source says which
  thread caused an event when it can, such as a forge comment carrying a thread's marker). Events that share a heading,
  such as new comments on one pull request, come as one list under it.
- A subscription ends when its subject finishes (a pull or merge request merged or closed, a Maven version
  resolvable, a thread archived or deleted), whichever of its events it selected. It also ends when it is canceled or
  its own thread is archived or deleted; a check under way then is dropped without a message.
- A failed check is retried once, five seconds later, before the thread hears about it.
- Messages are delivered with `bb.sdk.threads.send`. The new state is recorded only after delivery succeeds, so a
  failed delivery is retried on the next run.
- A failed check is reported to the thread once, and again when checking recovers.
- Subscriptions live in the plugin's SQLite database: the subject's kind and canonical form, the types (a JSON array)
  and filters (a JSON object from event type to filter), and the source's state.

## Checking it in production

`scripts/verify.sh [days]` checks that the plugin is running and logging no errors, compares each active
subscription's stored state with GitHub and GitLab (worked out independently of the plugin's code), and lists the
messages each thread received, flagging duplicates and missing "ended" messages. It needs network access and the
`bb` CLI, so run it outside any sandbox.

## Skills

- `skills/subscriptions/`: the agent-facing usage.
- `skills/forge-comments/`: keeps a thread from hearing about its own comments.
