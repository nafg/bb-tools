---
name: check-changes-against-skills
description: Have what this thread changes checked against the user's skills as it works, after every turn that changed files or commits, by a reviewer sub-thread or by this thread itself. Use when the user asks for a skills reviewer, or wants this thread to keep to their skills without having to point it at them.
---

# Check changes against skills

From now on, each time this thread finishes a turn that changed files or commits, what it changed gets checked against
some of the user's skills: the ones they name, or else `writing-code`, `writing-comments`, `writing-tests` and
`dividing-commits`. A reviewer does it, unless the user asks for this thread to check itself.

## A reviewer

The reviewer is a sub-thread that works in this thread's folder. Start it with the names of the skills:

```sh
scripts/start-reviewer.sh writing-code writing-comments writing-tests dividing-commits
```

When it finds something, it sends this thread a message. Fix what it is right about. It sends nothing when it finds
nothing.

To stop it, archive it.

## Checking itself

Subscribe this thread to its own turns that change files or commits, with `subscriptions_add`, naming the skills in
the prompt:

- `types`: `["bb.thread.turn.ended"]`
- `subject`: this thread's id
- `filters`: `{"bb.thread.turn.ended": {"any": [{"exists": ["files"]}, {"exists": ["commits"]}]}}`
- `prompt`: "Check what you changed, and any commits you made, against these skills, and fix what goes against them:
  writing-code, writing-comments, writing-tests, dividing-commits. Load the ones you don't have in front of you. This
  isn't a general code review."

A fix is a change too, so another check follows it, until one finds nothing to fix. The filter is what stops it then:
without it, every turn, a check that changed nothing included, would start another.

To stop, cancel the subscription.
