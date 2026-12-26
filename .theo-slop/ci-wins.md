# CI execution time

One candidate in `.github/workflows/ci.yml`. Configure the existing setup-java step with `cache: maven` and `cache-dependency-path: deps.edn` to reuse Maven artifacts across jobs on successive runs.

In Codex Cloud, `time clojure -Sforce -P -M:test` with an empty Maven repository took 6.207 s (67 download messages). Repeating with the populated 8.3 MiB repository took 1.819 s (zero downloads). Both calls force classpath resolution. The observed gross saving is 4.388 s per hit for test preparation. This single pair excludes queueing, cache transfer and save costs. Net hosted runner savings remain unverified, so the recommendation is documentation only.

The single job tests and builds once each. Full history supports the commit count in build.edn. PR cancellation and a 15 minute timeout are present. No Nix, Cargo, forced serial jobs or source-built CI tools appear in the workflow.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
