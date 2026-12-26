# CI execution time

One measurable opportunity concerns the pinned Leaf checkout. All 12 jobs in test.yml run make test. Makefile fetches full history into .deps/leaf and checks out LEAF_REF. A cache keyed by the exact pin could reuse that checkout. Verify HEAD on restore because Make treats any existing directory as current. Exclude bytecode and the moving integration dependencies.

Cloud VM wall seconds for `make LEAF_DIR="$path" "$path"` with a fresh temporary path per pair, timed with Python perf_counter_ns, excluding queue time.

| Pair | Clone and checkout | Existing directory |
| --- | ---: | ---: |
| 1 | 0.830851075 | 0.002297455 |
| 2 | 0.560076928 | 0.003470461 |
| 3 | 0.839744497 | 0.002999413 |

Median paired saving is 0.829 seconds per hit, about 9.94 aggregate runner seconds for 12 hits before cache overhead. These are local estimates. Cache transfer and action startup could erase the benefit. Measure hosted restore time before adoption.

PR concurrency cancellation and job timeouts are absent. Cancel superseded PR runs by PR number and set a timeout using hosted snapshot durations. Savings depend on overlap or hangs, with zero benefit for a single successful run. Neither control counts toward measured wins.

The 31.1 integration run changes Leaf and adds key-chord. Lint reuses the build target. No duplicate identical build, Nix or Cargo invocation, forced single-job option or explicit CI tool compilation appears. Both uses entries match release tags in actions.lock. Workflow unchanged.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
