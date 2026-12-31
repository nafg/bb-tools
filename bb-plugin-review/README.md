# bb-plugin-review

Makes reviewing a thread's commits quick. A [bb](https://github.com/get-bb/bb) plugin, written in Scala.js.

Agents commit through a tool instead of `git commit`. They say what the commit is for and divide its changes into ideas, with notes beside
single lines. The plugin writes the commit message from that, and shows each commit on a page of its own:

- the ideas in reading order, each with its code and notes
- names linked to their definition and uses, from the compiler, for the commit exactly as it is
- the compiler's errors and warnings
- what other models found when they were asked about the commit
- a tick on every block and message, which stays when the commit is amended or rebased, as long as that block is the same

The page opens in any browser: `bb review page` prints its address. It follows along while the thread commits and amends.

## Install

```
npm run build
bb plugin install .
```

It needs git 2.40 or later, a JVM, and [Bleep](https://bleep.build) to build it. For the checks it uses the `claude`, `codex` and `agy`
command line programs, whichever are there and signed in.

## Settings

- **Where agents commit with the review tools:** project names and thread ids, or `*`. A thread gets the tools when its next session starts.
- **Check commits:** whether other models check each commit before it is made. The commit's diff goes to the makers of the models that
  `questions.md` names.
- **Questions not to ask:** ids from `questions.md`.

## The checks

`questions.md` has the questions, what each is about, and which model answers it. The plugin reads the file each time, so an edit applies to
the next commit. A question that is often wrong can be reworded or given a stronger model there.

A commit isn't made while a problem is open. The author fixes it or says why not, and the page shows the reason. When no model answers, the
commit goes ahead, and the page says which questions weren't answered.

## Compiling

After each commit the plugin compiles the project through its build server (BSP): Bleep, Mill or sbt. sbt compiles
but gives no links yet. It uses the worktree while that is exactly at the commit, and otherwise a checkout of its own in
`~/.cache/bb-plugin-review`. That is removed when the thread is archived, or after three days without use. The files that `.worktreeinclude`
names are linked into it from the worktree.

## Several repositories

A thread's page has its commits in every repository, and those of its sub-threads, by repository. Each repository's commits land by
themselves.

## Commands

`bb review` lists them. They do the same as the tools, for a session that started without them.

## Parts

- `review-core`: diffs, ideas, messages, blocks and questions, without any input or output
- `review-build`: a JVM program that compiles over BSP and reads the SemanticDB files
- `review`: the plugin
- `page/index.html`: the page, read from disk at each request
- `skills/review-page`: what agents are told
