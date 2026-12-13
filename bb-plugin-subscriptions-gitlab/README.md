# bb-plugin-subscriptions-gitlab

A source for the subscriptions plugin (`bb-plugin-subscriptions`): the `gitlab.*` event types, whose kinds of subject
are a merge request (`gitlab.merge_request`), a branch (`gitlab.branch`) and a repository's tags (`gitlab.repository`),
each written as its URL. This plugin checks them through the `glab` CLI, using its existing login. The checking logic
is shared with the other forge plugin, in `bb-plugin-subscriptions-forge-shared`.

Build and install: `npm run build && bb plugin install . --yes`; after changes, `npm run reload`.
