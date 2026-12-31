---
name: review-page
description: Commit through the Review plugin, so that each commit gets a page that explains it to the reviewer. Use when about to commit, when amending or splitting a commit, when asked to land, integrate or merge the commits the user reviewed, when asked to explain an existing commit for its review page, or for the address of the thread's review page.
---

# Commit with the review tools

The user reviews commits on a page that shows them as a few ideas, each with its code and side notes. The page comes from what you say when
you commit, and so does the commit message.

1. Stage the changes of exactly one commit with `git add`. Stage files by name.
2. Call `review_list_changes`. It gives each change a number, and the list an id.
3. Call `review_commit` with the id and the explanation.

If your session doesn't have the tools, `bb review list`, `bb review commit <file.json>`, `bb review amend <file.json>` and `bb review land` do the same, and
`bb review schema` prints what the JSON has to be. Write the file outside the repository.

## When the user only calls this skill

They want to start reviewing. Get every commit of the task that isn't on its base branch yet ready to be read, in every repository, and
those of your sub-threads:

1. For each commit without an explanation, call `review_list_changes` with `commit` set to it, and its folder if it is in another
   repository. Then call `review_commit`. The commit itself stays as it is. Explain a sub-thread's commits yourself, unless it is working
   right now; then ask it to.
2. In each repository, call `review_branch`, and fix or answer what it finds.
3. Give the user the address of your page, and say in a sentence or two which commit to start with and what to look out for.

## Change a commit

The user talks to you while reading the page, so most changes are to a commit there already is. Change that commit, also when it isn't the
last. Don't add one that fixes it.

1. If the code changes, make the fix and stage it. Otherwise leave nothing staged.
2. Call `review_list_changes` with `amend` set to the commit. It shows the commit with the fix folded in, its explanation as it carries over,
   and the changes that are in no idea yet.
3. Call `review_amend` with the id and only what is different: a note, an idea's text, the reason, or a place for the new changes. If
   nothing else is different, the id is enough.

It works for any commit of the branch and leaves your worktree alone. The commits after it get new ids. The user's approvals stay on everything
that didn't change, and an open page moves on to the new commit.

If the fix can't be folded in without a conflict, nothing is changed. Then use `git commit --fixup` and `git rebase --autosquash`, and list
the commit again. Rebase, reorder and drop with git as usual: a commit keeps its explanation as long as its message stays the same and every
change still has a place.

When a sub-thread makes some of the commits, for example in another repository, the user reads them on your page too, and may give you what
they have to say about them. Pass it on to that thread with `bb thread tell`. If you commit in another repository yourself, give its folder
to `review_list_changes`.

When an answer you give the user would help anyone who reviews the commit, put it on the page as a note as well.

## Concerns

Each block, and the message, is approved, or the user has a concern with it, or it hasn't been reviewed. The user can write a concern on the
page, which sends it to you. Or they tell you while they read, mostly by voice. Then the first thing to do is to call `review_concern` with the
commit, the file, a line of the part they mean, and what they said, so that they see it appear where it belongs. If you can't tell which part
they mean, ask. Then act on it: change the commit, or answer.

A concern is settled when the user approves the part as it is, or when the part changes. A part that changed is without its concerns, and the
user reviews it anew.

## Questions of yours

What you need the user to decide about a commit goes on the page too, with `review_question`, right after you commit, each beside the code it
is about. In `text`, say how it is now and what is wrong with that or has to be decided. Then give one of these, or both:

- **`bug`, for something that goes wrong:** the exact steps that show it, what happens then, and what should happen. Try the steps if you can,
  and say whether you did. The steps let the user judge whether anyone would ever do that. "This could fail if two requests overlap" isn't
  enough: find out how to make it happen. If you can't, or only something absurd would, don't raise it. A bug that this commit makes and that
  you can fix, you just fix.
- **`decision`, when the user has to choose:** the choices, and for each who would notice what if it is that one. Name real people, such as a
  role among those who use the software, and what is different for them. "A clerk can't see what another clerk sent" is something to decide on;
  "one more query" is not, until you can say who waits, and how long. If nobody would notice, decide it yourself. Say which one you would take
  and why.

What the user only has to know is a note, not a question. When you hand over the page, say how many questions are waiting there.

The user answers on the page, which sends you the answer, or tells you. If they tell you, call `review_answer` with the question's number and
the choice or their words, before you act on it. The answer may be something you didn't list. It stays on the page with the question, also
when the commit changes. Approving the code doesn't answer a question. If one no longer matters, take it back with `withdraw`.

`bb review ask`, `bb review answer` and `bb review withdraw` do the same.

## The checks

Before a commit is made or changed, other models answer questions about it: whether each definition, comment and test earns its place, whether
the commit does one thing, whether the message is true. Only the questions that apply are asked. It takes a minute or two. If they find
something, the call is refused with a list of problems, each with an id that begins with the question's name.

- **It's right:** fix it, stage the fix, call `review_list_changes`, then `review_amend` with only what is different. Your explanation is
  kept, also for a commit that wasn't made yet.
- **It's wrong, or fixing it isn't worth it:** call `review_amend` with the same id and `disagree`, with the problem's id and why. The user
  reads the reason, so make it one they can judge without asking you.

The models make mistakes, so look at the evidence before you change anything. But don't disagree just to be done: what you leave for the
user to find costs them more than it costs you. An answer is kept as long as what it is about stays the same.

`bb review check <commit>` asks the questions about a commit that was made without them.

How the commits of the branch go together is checked too: their order, whether one only mends an earlier one, whether the work is divided so
that each is easy to judge. That is done when your turn ends, if the branch has changed, and you get a message with what was found. Fix
it by moving changes between the commits, or call `review_branch` with why in `disagree` (`bb review branch --disagree <id> <why>`). Before you
hand over a branch, call `review_branch` yourself, so that the user doesn't start on commits that are about to change.

The questions come from the plugin's defaults, or from `bb-review.conf` in the repository's top folder on the branch the commits go to. When
the user wants a project to have other questions or models, or another place for its release notes, change that file. The plugin's README says
how.

## Land what was reviewed

The user approves each block and message on the page. When they ask to land, integrate or merge what they reviewed, or a message says they
pressed Land:

1. Call `review_land` with `check` (`bb review land --check`). It lists what would land, where it stops and why, and what has to happen first.
2. If the branch it goes to has moved on, rebase onto the local branch, not `origin/…`. Approvals stay on what the rebase doesn't change; if
   some are lost, tell the user what there is to look at again.
3. Make sure each of those commits passes the checks the repository requires. The plugin compiles them, but runs no tests.
4. Call `review_land`, with `prepared` once everything that has to happen first has happened. If that is something only the user can do, ask.
5. Tell the user what landed and where it stopped.

A repository that takes work through pull or merge requests has its own way, which is the one to follow there. Never move the branch in
another way when `review_land` refuses.

## Ideas

An idea is something the reviewer can take in and judge as one thing. It isn't a file, and often its changes are in several.

- `main` is what the commit is for. `needed-first` is what the main change builds on. `follows` is what has to change because of it.
- Put the ideas, and the changes within each, in the order in which they are easiest to understand.
- Ideas that don't depend on each other belong in separate commits.

## Notes

A note sits beside one line. Write one only where a reviewer would stop and wonder: why it is done this way, what else was tried, what it
relies on. Don't say what the code already says. Set `look` for a decision or a risk the reviewer must not miss.

## What happens next

The plugin compiles the commit in your worktree and shows the result on the page. Don't start another build for it. The compiler reads the
worktree, so the result is lost if you change files before it is done; the last commit is then compiled when your turn ends.
