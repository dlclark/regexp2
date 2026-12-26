# Contributing to regexp2

Follow [Authoring a change](#authoring-a-change) or [Reviewing a change](#reviewing-a-change)
for your task. Both workflows use the [shared checks](#shared-checks).

**Backward compatibility is a primary design constraint.** Preserve established
observable behavior, even when it appears incorrect or inconsistent. Treat any
change that causes a previously successful pattern to fail or changes its
matches, captures, or replacements as a potential breaking change. Do not
discount compatibility risks based on assumptions about how rarely a feature
is used. Require explicit maintainer agreement before recommending such a
change.

## Authoring a change

### Establish the behavior

- Reduce the issue to a pattern, options, input and public API call. Check the
  expected result against the [compatibility policy](README.md#compatibility-and-unicode-case-folding).
  Trace the cause and check related paths for the same mistake.
- For a bug, write the smallest regression test first. Run it against the
  unchanged code, confirm it fails for the expected reason, then fix the code,
  rerun the test and keep it. For an optimization, measure the baseline first.

### Write black-box tests

- Extend the closest existing test table or file, using its package. Exercise
  the public API even from `package regexp2`. Test a component directly when it
  has a stable contract. Avoid assertions about tree shape, opcode dumps,
  private fields or which optimization ran.
- Check errors and assert the observable result. Successful compilation can
  hide a literal fallback. Include a match and a near miss, or a rejected
  pattern and a nearby valid one. See `TestEscapeBELRoundTrip` in
  [regexp_ecma_escapes_test.go](regexp_ecma_escapes_test.go).
- Cover distinct cases from the issue. Use broad differential checks during
  investigation and keep a focused, fast set of examples in the suite.
  Cite the relevant spec rule or Test262 case for subtle ECMAScript behavior.

### Implement and verify

- Choose the simplest correct fix. Reuse logic where semantics agree. Keep
  different modes independent where their rules differ. Check all callers
  before changing a shared helper.
- Follow nearby Go style. Prefer existing files for related code, tests and
  benchmarks. Remove unused parameters and unnecessary conversions. Explain
  why shortcuts are safe. Preserve the v2 API and document user-visible
  changes in Go docs and the README.
- Format changed Go files with `gofmt` and run the relevant [shared checks](#shared-checks).
  Include a benchmark for a new optimization. If one workload gets slower,
  isolate the cause and remeasure after refining the fix.

### Finish with an independent review

1. Once the change is complete and tested, ask a fresh sub-agent to follow
   [Reviewing a change](#reviewing-a-change). Give it the original issue or
   task, the base revision and the exact changes to review, including untracked
   files. Start with a clean context where supported. Leave out your diagnosis,
   proposed rationale and conclusions. Ask for findings only, without edits.
2. Reproduce the findings, address confirmed problems and rerun affected
   checks. Have the reviewer recheck substantial revisions. If sub-agents
   are unavailable, follow the review steps yourself and disclose that the
   review was a self-review.
3. In the PR description, briefly explain how you found regexp2 and what
   prompted you to investigate this particular problem. Summarize the
   problem, root cause, fix and verification. Include
   relevant before/after measurements, any slowdowns, unresolved findings
   and checks you could not run.

## Reviewing a change

Review independently, including when another agent requests the review.
Return findings to the requester. Leave the patch unchanged and do not
delegate another review.

1. **Start from the issue.** Before reading the diff, establish the expected
   behavior from the public contract and applicable spec. Reproduce the issue
   on the actual base revision. Trace the cause and decide how you would solve
   it. Treat every PR claim, including reported measurements, as unverified.
2. **Compare the approach.** Could a smaller or clearer change solve the whole
   problem? Check style, duplication, unnecessary APIs, hot-path work and
   effects on other callers. Look for related failures beyond the reported case.
3. **Challenge the tests.** Would the [black-box tests](#write-black-box-tests)
   still pass after a correct rewrite of the internals? For a bug fix, run the
   regression test against the base and the patch. Would it catch a skipped
   endpoint, an ignored option or the wrong match position? Try a deliberate
   fault in a disposable copy if unsure.
4. **Look for regressions.** Use the [shared checks](#shared-checks). Test
   unaffected modes and neighboring inputs. Compare identical cases on base
   and patch. Verify performance claims yourself. On updates, recheck prior
   findings and probe for regressions introduced by the fixes.
5. **Report concisely.** Lead with the most serious findings. Treat a confirmed
   behavior regression outside the intended scope as a blocker. Distinguish
   it from a pre-existing bug, a missing test or a style suggestion. Give a
   file and line, a minimal example, expected and observed results and why
   they matter. Focus on what needs fixing and why. If there are no findings,
   say so. State what you verified and any remaining gaps.

## Shared checks

Select checks based on the change. Report which commands and architectures
actually ran.

### Compatibility and regression risks

- **Compatibility.** Default mode uses .NET-style semantics with Go simple
  folding. Compare shared RE2 features with Go's `regexp` and ECMAScript
  behavior with ECMA-262 or a JS engine using equivalent flags. Account for
  different index units and intentional regexp2 extensions.
  When a change diverges from .NET behavior, intentionally or otherwise,
  search upstream issues and PRs for prior discussion and compatibility
  decisions. Distinguish confirmed upstream bugs from behavior deliberately
  retained for compatibility.
- **Options.** Test with the relevant flag both on and off. Check combined flags,
  precedence and scoped inline options, including turning a flag off inside a
  group. For example, `^[a-z]$` on `K` (U+212A) gives no match with
  `ECMAScript|IgnoreCase` and matches when `Unicode` is added.
- **Parsing.** Check escapes inside and outside character classes, negation,
  unions and subtraction. If syntax changes, verify that `Escape` still produces
  a pattern that matches the original text.
- **Search and captures.** Compare string and rune inputs, boolean and full
  matches, forward and `RightToLeft` searches. Try multibyte text before a
  nonzero start. `FindStringMatchStartingAt` takes a byte offset, while
  `RuneIndex` and `RuneLength` count runes. Check exact spans, captures and
  iteration through the last match, especially after zero-width matches.
- **Errors and limits.** Distinguish a miss from a timeout or backtracking
  stack error. Verify wrapped errors with `errors.Is` and keep input text out
  of timeout messages.
- **Optimizations.** A prefilter may admit extra candidates but must never skip
  a valid start. Check alternatives in both orders, optional paths, lookarounds
  and cases that require backtracking. Fall back when the optimization cannot
  prove it's safe. Check interpreter and `regexp2cg` behavior and preserve the
  contracts used by previously generated Go code.
- **Shared state.** A compiled `Regexp` supports concurrent matching. Check for
  shared backing arrays, mutation across compilations, stale pooled state and
  retention of large inputs. Exercise cache limits and disabled caches.
- **Portability.** Check 32-bit and 64-bit arithmetic before adding offsets,
  multiplying repeat counts or converting to `int`. Check atomic alignment.
  A huge repeat in one alternative and a short match in another can expose
  overflow with a tiny input. See `TestRequiredLandmarkLargeRepeatCount` in
  [regexp_search_test.go](regexp_search_test.go).

### Tests and benchmarks

- For Go changes, run `go test ./...` and `go vet ./...`.
  For shared state, run `go test -race ./...`. For word-size risks, run
  `GOARCH=386 go test ./...` on Linux with 386 support as well as a 64-bit run.
  Cross-compilation alone cannot catch runtime overflow. Check the
  [CI matrix](.circleci/config.yml) for platform coverage.
- Assess downstream performance effects even when the change itself appears
  inexpensive. Parser and tree changes can alter generated instructions,
  optimization eligibility, capture storage and backtracking requirements.
  Benchmark representative affected patterns whenever those effects are possible.
- For performance-sensitive changes, benchmark real patterns through the public
  API. Measure compilation separately from matching. Try common hits, misses
  and long near misses at increasing sizes to expose repeated scans. Check
  nested repeats for excessive compile time and memory. Check the cost with
  optional features disabled. Keep timing assertions out of unit tests.
- Run the same benchmark on the actual base and patch with the same toolchain
  and hardware. Use `go test -run '^$' -bench '<name>' -benchmem -count=5 .`
  and compare with `benchstat`. For the full suite, use `task benchcmp -- <base-commit>`
  (defaults to HEAD and caches baselines). If the benchmark is new, run it
  on the base too. Avoid maintaining a test-only copy of the old algorithm.
