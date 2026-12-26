# Independent disproof

Reviewed `fe36a69dd54fc2698bfd8a951f63b02f7057d233`. The six numbered findings split evenly across the three verdicts. Including the two separate performance leads gives **3 survived, 3 disproved, 2 vetoed**.

I compared all seven public Vars and their arities from ns-publics with api-surface.before.txt. They match. Repository search cannot rule out downstream callers. find-if serves registration and lookup. The dev namespace enables instrumentation and the Python reference exercises Python argparse independently. No victim sleeps or cancellation tests were found. The workflow timeout and concurrency cancellation remain intact.

The CLI dependency resolver failed during HTTP transport. Running the pinned test namespace directly with clojure.test on Clojure 1.12.8 passed 10 tests and 62 assertions, matching the baseline counts. The two in-memory experiments below each passed the same suite. These runs do not reproduce the baseline's Kaocha startup timings.

## 1. Public helper (vetoed)

core.clj:29-41,142 and core_test.clj:111-116

get-option-key throws on --. Registration with :dest :rest parses it successfully because no key inference is needed. No internal caller was found, but the exported Var has a Malli schema and independent clients can rely on its exceptions. Preserve it.

## 2. Different consumption contracts (disproved)

core.clj:15-27,88-103,130 and core_test.clj:19-25,41-57,59-72

take! rejects -1 and advances an atom after each accepted value, even before a later failure. take-values accepts -1, counts attached values, returns the remainder and reports structured errors. Shared loop shape alone gives no reason to combine them.

## 3. Entrypoint wording (disproved)

core.clj:148-151 and build.edn

The uberjar uses argparse.core as main. The short docstring is accurate even though it omits the info log. No repeated block or behavioral defect justifies an edit.

## 4. Nil action coverage gap (survived)

core_test.clj:74-95,118-131 and core.clj:71-74,131-136

In memory I wrapped parse-args to merge only non-nil result entries over the initial map or defaults. All 62 assertions still passed. With --nil registered using :default :unset and :action (constantly nil), the wrapper incorrectly returned :unset for --nil=v where the original returned nil. Assert :unset on omission and nil on presence. The false action and shared-default tests do not catch this regression.

## 5. Present nil loses token diagnostics (survived)

core.clj:92-102,113-118,145-146 and core_test.clj:49-57,68-69

For -x, ["-x" nil] and ["-x"] give identical :missing-value data (expected 1, received 0). With --pair of arity two, ["--pair=v" nil] likewise looks exhausted at one. A leading nil and a value of 123 yield :invalid-token. The sequence schema admits both. first loses presence information before the type check. Distinguish exhaustion from a present invalid token and retain the missing-value counts for exhaustion and option boundaries. This affects malformed programmatic input only. Consumers matching :reason would observe a change.

## 6. Slash destination compatibility (vetoed)

core.clj:47-74 and README add-argument and parse-args

--a/b=v produces {:a/b "v"} by inference and {:b "v"} with :dest :a/b. The README asks callers for an unqualified :dest, so the explicit round trip uses an unsupported parameter. The inferred namespace still merits clarification. Stripping it would collapse --a/b and --b into one result and default slot. Preserve existing keys pending a compatibility decision.

## 10wh. Large-parser lookup only (survived)

10wh.md and core.clj:71,76-86,105-136

Indexing clears 1.5x for many late attached matches. The short case regresses. Limit the finding to the measured workload. Preserve first registration for overlapping aliases, exact matches before splitting, both parse arities and existing parser maps. A mandatory per-parse index fails the short-case comparison.

## ci. Unverified CI savings (disproved)

ci-wins.md, .github/workflows/ci.yml, deps.edn and build.edn

The 6.207 s versus 1.819 s pair times forced local dependency preparation. The single test-and-build job already shares local artifacts between steps. A cross-run cache incurs restore and save costs absent from the pair. No verified hosted job speedup or deterministic test reduction. Keep full history for commit-count versioning.

## Independent timing check

OpenJDK 21, Clojure 1.12.8, -Xmx512m. Repeat 10wh.md with six warmup pairs then twelve measured pairs alternating AB and BA starting AB. Rows show [linear, indexed] batch ns in execution-pair order. Include index construction and full result equality. Geometric mean of linear/indexed. Raw pairs are in disproof.json.

| Options | Attached tokens | Parses per batch | Speedup |
| ---: | --- | ---: | ---: |
| 512 | --o384=v through --o511=v | 20 | 7.936x |
| 4 | --o3=v | 10000 | 0.406x |

The large case won all twelve pairs and the small case lost all twelve. For the separate compatibility run I rebound private find-option and prepared the reverse-order index on entry to parse-args for nonempty registrations. Existing tests cover literal equals signs and attached values but do not prove equivalence for arbitrary downstream maps. No general rollout follows from these timings.

WORKFLOW_ACTIONS_LOCK_NEEDED: no
