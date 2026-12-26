# Stage 2 independent disproof

Reviewed conao3/leaf-keywords.el at `5cdf6b4b8592f794894d6b19ab06a8f8a9e795bb`.

**8 survived, 3 disproved, 0 vetoed.** Counts cover the 11 audit IDs. Performance and CI leads are assessed separately.

Static review via GitHub after Cloud provisioning failed. Read all six audit artifacts. Rechecked arithmetic and modeled ordering independently. No fresh Emacs run. Preserve the entire api-surface.before.txt inventory, including generated keyword switches. No source, test or workflow edits.

No proposed change touches a timeout or cancellation victim sleep. No fixed sleep found in the reviewed test or CI paths.

WORKFLOW_ACTIONS_LOCK_NEEDED: no

## Audit findings

### S1 Implicit hook forms disappear (survived)

leaf-keywords.el:376-414,510-514 and README.org:1422-1425. The grouper queues debug-on-error and (message "ok") together. The symbol test succeeds but the suffix loop consumes nothing, so zero entries reach expansion. A symbol is a valid expression. Even nil loses the following call. Use the hook predicate at dispatch and retain explicit multi-hook order. Tests at 1329-1422 and 2177-2199 start implicit bodies with lists.

### S2 Expected error can pass on success (survived)

cort-test.el:128-143,202-207,241-249. For (probe :cort-error error 42), (eval 42) returns 42 and the runner accepts any non-nil result. No registered case uses this documented method. Normal completion must fail even for truthy values. Evaluate the supplied form once and preserve unexpected errors.

### S3 Failure output repeats side effects (survived)

cort-test.el:143,153-185,241-249. With a global counter initially zero, (:equal 0 (cl-incf counter)) compares 1 but prints 2. A second signal can even reclassify a failure as an error. This affects ordinary mismatches only. Retain the first result for reporting without changing public calling conventions.

### S4 Missing key-chord counted as coverage (survived)

leaf-keywords-tests.el:2046-2061. When featurep is false, equal compares nil with nil and cort-test.el:243-257 counts a pass without reading input. The baseline identifies this case among 158 passes. Report it as skipped when absent. Keep the 31.1 integration run and its actual event assertion.

### S5 Missing transient counted as coverage (survived)

leaf-keywords-tests.el:149-156. When locate-library fails, both operands are nil and no menu is built. The preceding autoload check is separate. Distinguish this skipped assertion only when unavailable. There is no evidence of this skip in the recorded Emacs 30.1 run.

### S6 Unused test macro (survived)

leaf-keywords-tests.el:96-116,2254. match-expansion-let occurs only at its definition in the reviewed files. The registered expansion cases use cort-deftest-with-macroexpand directly. The test file does not provide a feature and the wrapper is absent from the package API. Limit removal to this definition.

### S7 Unreachable autoload shim (survived)

Package header line 10, README.org:62 and the CI matrix agree on Emacs 24.4. In emacs-mirror/emacs at emacs-24.4, src/eval.c:1919 defines autoload-do-load and line 3888 registers it. The test guard at 41-64 is dead on supported stock builds. Its typos are latent. Keep the independent macroexpand-1 guard at 66-89, whose caller is line 111.

### S8 Redundant mapcan fallback (survived)

leaf-keywords.el:10,37,595-603 requires Leaf >= 4.5.5 before the distributed-list path. Leaf 1e363fe1 (4.5.5) at 513-515 installs mapcan via eval-and-compile if absent. Integration 23eaa32a (4.6.0) also installs the alias, which already existed at 11749d08 (3.4.9). A caller would have to undo that binding on the checked versions. Only the fallback choice is redundant. Preserve the public helper, optional arguments and recursive distribution even though line 343 omits distribute.

### S9 Both setters are live (disproved)

leaf-keywords.el:47-57,162-217 and leaf-keywords-tests.el:240-245. Separate Custom properties call both documented names. Sharing two small operations fixes no demonstrated defect and could couple independently advised setters.

### S10 Both insertion helpers are public (disproved)

leaf-keywords.el:534-558,843-876 and test/lint.el:8-10. The initializer uses before, but lint explicitly recognizes both legacy names. Inserting x at both a anchors in (a a) gives (x a x a) versus (a x a x). Missing anchors warn. No verified benefit justifies changing these contracts.

### S11 Comment-only churn (disproved)

leaf-keywords.el:839-910. The comments mark restoration, normalization precedence and optional loading within a long initializer. Removing three labels fixes no defect. Retain placement notes too.

## Additional leads

### Repeated hook expansion (survived)

leaf-keywords.el:510-514,763-773. For 2,000 one-form entries sharing a hook, append recopies 1 through 1,999 prior cells, totaling 1,999,000. Push onto fresh per-hook lists and reverse once per body to preserve first-seen hook and form order without modifying shared input. A separate JS model matched all 4,096 six-entry sequences over two hooks with empty or two-form bodies. Recomputing the 12 five-expansion A/B ratios in 10wh.md gives minimum 404.57x, median 997.91x and third smallest 891.44x. All exceed 1.5x. Fixed-order synthetic measurements support only this repeated-hook workload. Distinct-hook assq costs remain. Preserve the shared-body behavior asserted at tests:2177-2199.

### Checkout cache (disproved)

Makefile uses a directory target and test.yml has 12 matrix jobs. The 0.829 s median saving in ci-wins.md compares a clone with an existing directory, excluding hosted restore and pin verification. No verified net win. The current-dependency integration job has different inputs and lint depends on build.

### PR cancellation and job timeout (disproved)

Neither overlap nor hangs were measured. No deterministic savings or justified timeout. Leave the matrix and workflow intact.
