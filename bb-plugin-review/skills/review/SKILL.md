---
name: review
description: Commit through the Review plugin, so that each commit gets a page that explains it to the reviewer. Use when about to commit, when amending or splitting a commit, when asked to explain an existing commit for its review page, or for the address of the thread's review page.
---

# Commit with the review tools

The user reviews commits on a page that shows them as a few ideas, each with its code and side notes. The page comes from what you say when
you commit, and so does the commit message.

1. Stage the changes of exactly one commit with `git add`. Stage files by name.
2. Call `review_list_changes`. It gives each change a number, and the list an id.
3. Call `review_commit` with the id and the explanation.

If your session doesn't have the tools, `bb review list` and `bb review commit <file.json>` do the same, and `bb review schema` prints what
the JSON has to be. Write the file outside the repository.

- To amend, stage and pass `amend: true` to `review_list_changes`. Explain the whole amended commit, not only what is new.
- Rebase, reorder and drop with git as usual. A commit whose changes and message stay the same keeps its explanation.
- For a commit made or changed in another way, pass `commit` to `review_list_changes`, then explain it with `review_commit`. The commit
  itself isn't touched.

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
