# bb-plugin-subscriptions-github

A source for the subscriptions plugin (`bb-plugin-subscriptions`): the `github.*` event types, whose kinds of subject
are a pull request (`github.pull_request`), a branch (`github.branch`) and a repository's tags (`github.repository`),
each written as its URL. This plugin checks them through the `gh` CLI, using its existing login. The checking logic is
shared with the other forge plugin, in `bb-plugin-subscriptions-forge-shared`.

Build and install: `npm run build && bb plugin install . --yes`; after changes, `npm run reload`.
