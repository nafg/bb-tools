# bb-plugin-subscriptions-local-git

A source for the subscriptions plugin (`bb-plugin-subscriptions`): the `git.*` event types. Threads subscribe to a
local branch (`git.branch`), written `/absolute/path/to/repo#branch`, and hear each time it moves, with the new
commits' subjects: forward (`git.branch.moved.forward`) or rewritten (`git.branch.moved.rewritten`). It runs `git` on
the machine running the bb server, so the repository has to be there.

Build and install: `npm run build && bb plugin install . --yes`; after changes, `npm run reload`.
