# Leaf keywords audit

Stage 1 review of leaf-keywords.el, leaf-keywords-tests.el, cort-test.el, test/lint.el, Makefile, git-hooks/pre-commit and .github/workflows/test.yml. Findings await independent verification. No unconditional always-pass test or fixed sleep found. The two conditional passes depend on installed libraries.

## S1 bug (leaf-keywords.el:407-414)

An implicit hook body starting with a symbol disappears. With protection and path expansion disabled, `(leaf foo :mode-hook debug-on-error (message "ok"))` expands to `(prog1 'foo)`. The symbol branch collects zero hooks and drops the following call. Check for a hook suffix before choosing that branch.

## S2 bug (cort-test.el:136-140)

`(cort-test-test '(probe :cort-error error 42))` returns 42, so a normal truthy return passes an expected-error check. No registered case uses this method. Check that normal completion always fails.

## S3 bug (cort-test.el:143,182)

Failure reporting evaluates GIVEN again. A stateful expression such as `(cl-incf counter)` can increment twice and print a different result. Capture the first value for diagnostics.

## S4 conditional pass (leaf-keywords-tests.el:2046-2061)

Without key-chord, both sides of leaf/chord-input reduce to nil. The pinned run counts this as passed. Preserve the current dependency job that exercises the input method and distinguish skips in the baseline.

## S5 conditional pass (leaf-keywords-tests.el:149-156)

Without transient, the menu creation check compares nil with nil. Count this case as skipped on those versions. Keep coverage where transient is available.

## S6 unused wrapper (leaf-keywords-tests.el:114-116)

`match-expansion-let` has no call sites. The expansion suite uses `cort-deftest-with-macroexpand`.

## S7 legacy path (leaf-keywords-tests.el:41-64)

Emacs 24.4 already defines autoload-do-load in src/eval.c. The fallback references funnname and macro_only and uses ignore-errors outside its let. Verify the minimum version before pruning. The separate macroexpand-1 guard needs its own compatibility check.

## S8 legacy path (leaf-keywords.el:602)

Pinned Leaf defines mapcan when absent (.deps/leaf/leaf.el:513-515). The fallback arm is unreachable with that pin. Verify other supported Leaf versions.

## S9 duplicate logic (leaf-keywords.el:47-57)

Both Custom setters set the default and call the initializer under the same flag. Share the implementation while retaining both public names.

## S10 duplicate logic (leaf-keywords.el:534-559)

Both insertion helpers walk the list, track matches, warn and reverse. Only the position of the anchor differs. Preserve duplicate-anchor and missing-anchor behavior.

## S11 repeated comments (leaf-keywords.el:839,878,904)

Comments restate the adjacent restore, prepend and require operations. The placement comments elsewhere describe keyword order and have independent value.
