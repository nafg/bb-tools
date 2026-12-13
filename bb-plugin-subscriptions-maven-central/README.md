# bb-plugin-subscriptions-maven-central

A source for the subscriptions plugin (`bb-plugin-subscriptions`): the `maven_central.*` event types. Threads
subscribe to a version (`maven_central.version`, written `group:artifact:version`) and hear when it can be resolved,
or to an artifact (`maven_central.artifact`, written `group:artifact`) and hear of each new version. It reads
repo1.maven.org directly, bypassing the CDN's cache, since the search site lags far behind what builds can resolve.

Build and install: `npm run build && bb plugin install . --yes`; after changes, `npm run reload`.
