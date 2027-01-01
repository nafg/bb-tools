# bb-plugin-review

Makes reviewing a thread's commits quick. A [bb](https://github.com/get-bb/bb) plugin, written in Scala.js.

Agents commit through a tool instead of `git commit`. They say what the commit is for and divide its changes into ideas, with notes beside
single lines. The plugin writes the commit message from that, and shows each commit on a page of its own:

- the ideas in reading order, each with its code and notes
- names linked to their definition and uses, from the compiler, for the commit exactly as it is
- the compiler's errors and warnings
- what other models found when they were asked about the commit
- every block and message to approve, or to say a concern with, which goes to the thread; both stay when the
  commit is amended or rebased, as long as that block is the same
- the agent's questions, each a choice or a possible bug, beside the code they are about; the answers go to the
  thread and stay on the page

The page opens in any browser: `bb review page` prints its address. It follows along while the thread commits and amends. Its "Other threads"
leads to all threads with commits that haven't landed, whether or not they were made with the tools.

In bb, a thread with such commits has a "Review" section under its Changes: the commits that still wait for the user, what each waits for,
and how many files aren't committed. On a phone or in a narrow pane it is one line above the message box. A click opens the page in the side
panel.

In a corner the page shows whether its thread is working, and the user's time on the commit's thread today. Time with the page counts there, through
the Activity Recorder plugin, while the page can be seen and the user did something in it in the last five minutes, until the page
loses the focus.

## Workload

"Workload" in bb's sidebar shows all open threads as the tree they are: how many commits of each wait for review, which emails wait for an answer
and since when, how far its steps are, and what was closed lately. An open thread is work that is still open, and an archived one is done.
Threads that only serve another one, such as reviewers and releases, aren't shown. A click on one shows its brief, its steps and its commits.

Emails come from the AgentMail plugin, briefs from Thread Summaries and steps from Plan Progress. Without one of them, that part is missing.

In bb it is a panel, and "Open in its own window" opens it in the browser. "Show to others" does that too, narrowed to the chosen projects
and to emails from the chosen domain. It leaves out briefs, notes on emails, threads whose title says that they are about security, and
those that you chose to leave out, with everything under them. Look it over first: titles are shown as they are.

## Progress

`…/http/progress?group=<name>&title=<heading>` is a page to show a client: what was worked on today, yesterday, in the last weeks and in each month
of the past year, and every task that is open. `group` is what the names of the client's projects start with, before " - ".

A task is a thread with all the threads under it. Threads whose title starts with "Area:" only gather tasks, so those under them stand for
themselves. When a task was worked on comes from the Activity Recorder plugin, and the lines on what was done from Thread Summaries. The changes
made to the system are the commits on the main branch of each repository on the server that is in a folder named after the group and that the
plugin has seen, and the release notes are the `Changelog` trailers of those that were released with a tag. An open task "waits for review" as
long as it has commits that haven't landed, also when they are approved.

The areas that the open tasks are divided into, and words that keep a task or a line off the page, are saved for each group with
`POST …/http/work-themes?group=<name>`, as a list of `{title, about, words}` and `{hide}`, where `words` and `hide` are regular expressions. A task
belongs to the first area whose `words` are in its name.

The page also leaves out threads whose title says that they organize or check other work, and what looks like it is about security, billing or
people's phone numbers. It goes by words, so look it over first. Only the
page hides it: the server sends everything, so show the page on your own screen, and don't send its address.

## Install

```
npm install
npm run build
bb plugin install .
```

It needs [Bleep](https://bleep.build) to build it, and git 2.40 or later on each machine that threads work on. For the checks it uses the
`claude`, `codex` and `agy` command line programs, whichever are there and signed in.

## Several machines

Commits, checks and compiling happen on the machine that the thread works on. bb's server only keeps the results and shows the pages, so the
page of a thread can't show its commits while that machine isn't connected. bb puts the plugin's part on each machine by itself. For
compiling, a machine needs Java 17 or later, or [mise](https://mise.jdx.dev) to install it.

## Settings

- **Where agents commit with the review tools:** project names and thread ids, or `*`. A thread gets the tools when its next session starts.
- **Check commits:** whether other models check each commit before it is made. The commit's diff goes to the makers of the models that the
  project's questions name.

### Per project

A project says how its commits are reviewed in `bb-review.conf`, in the top folder of its repository. Without that file it gets the plugin's
`review-defaults.conf`, which has all the questions and explains each setting. The file is [HOCON](https://github.com/lightbend/config), so it
can include the defaults and say only what is different:

```
include required(classpath("review-defaults.conf"))

# This project has its release notes in trailers.
releaseNotes = trailers

questions {
  # Leave a question out
  commit-is-worth-making.enabled = false
  # Ask stronger models, by a name that the defaults have for them
  comment-is-true.models = ${models.careful}
  # Ask one of its own
  sql-is-portable {
    about = definitions
    title = "Does the SQL work on every database?"
    models = ${models.quick}
    ask = "Does a new query use something that only PostgreSQL has?"
  }
}

# Other models for every question that refers to ${models.quick}
models.quick = [{ model = sonnet, effort = low }]
```

A file that doesn't include the defaults has only its own questions.

The plugin reads the file from the branch that the commits go to, such as `master`, not from the worktree. So a change applies to every
branch as soon as it lands, and a commit can't change the questions that it is asked itself. While the file has a mistake, no commit is made,
and the agent is told the mistake and its line.

## The checks

A commit isn't made while a problem is open. The author fixes it or says why not, and the page shows the reason. When no model answers, the
commit goes ahead, and the page says which questions weren't answered.

An answer holds until what it is about changes, so a rebase doesn't have the questions asked again. A question about definitions, comments or
tests is asked again when the commit's changes in the files that have those do, or, with `dependsOnWholeCommit = true`, when any of its changes do.

Questions about the branch, such as whether its commits are in the easiest order, are asked when a turn ends that changed it, and there are
two commits or more. The thread is sent what they find. In the sidebar, a click on the branch shows the answers.

What has to happen before a commit lands, such as a release of something it needs, is on its page and with its branch, not in its message.

The defaults ask for everything that can be seen in a commit of what these skills say: `writing-code`, `writing-comments`, `writing-tests`,
`naming-type-hierarchies`, `writing-commit-messages` and `dividing-commits`. When one of those changes, the questions have to follow.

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
- `review-build`: a JVM program that compiles over BSP and reads the SemanticDB files and the settings of projects
- `review`: the plugin's part in bb's server
- `review-host`: its part on each machine, which runs git, the models and `review-build` there
- `review-machine`: what those two have in common, such as the calls from one to the other
- `page`: the pages, read from disk at each request, and `shared.js`, what they have in common
- `app.tsx`: the section, the side panel tab and the workload page in bb
- `skills/review-page`: what agents are told
