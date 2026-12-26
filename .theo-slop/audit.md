# Stage 1 audit

Stage 1 review only. All findings require independent verification.

Full review covers `src/argparse/core.clj`, `test/argparse/core_test.clj`, `dev/user.clj`, `dev/refference.py`, `dev/test_refference.py`.

No wholly infallible tests, redundant wrappers, repetitive inline comments or fixed sleeps found. find-if is public and used by both registration and lookup.

## 1. legacy helper

`src/argparse/core.clj:29-41`

get-option-key has no repository caller. Its prefix rules reject "--" even though add-argument supports that alias with an explicit destination. Preserve this public Var pending external usage review.

## 2. duplicated logic

`src/argparse/core.clj:15-27,88-103`

take! and take-values both collect a fixed count and check for missing or dash-prefixed values. Only take-values accepts negative numbers. take! mutates an atom and has independent tests, so direct substitution would break its contract.

## 3. repetitive documentation

`src/argparse/core.clj:149`

The -main docstring says only "The entrypoint." It omits the observable behavior of logging argv.

## 4. test coverage

`test/argparse/core_test.clj:83-89`

The nil action and its default both yield nil. Ignoring the action result and retaining the default passes this field check. Use a non-nil sentinel default to distinguish them. Other fields can still fail this assertion.

## 5. diagnostic inconsistency

`src/argparse/core.clj:92-102,116-118`

With -x registered, ["-x" nil] produces :missing-value just like ["-x"]. The nil? check conflates a present invalid token with exhaustion. Other non-string values and a leading nil produce :invalid-token. Check sequence exhaustion separately if nil should follow the same rule.

## 6. destination inconsistency

`src/argparse/core.clj:60-67`

The alias "--a/b" infers the namespaced key :a/b despite the README specifying unqualified destinations. Passing that inferred keyword explicitly as :dest yields :b because name drops its namespace. Specify slash handling before changing returned keys.

## Reproduction

Run with `clojure -M probe.clj` to print the public API and verify the two edge cases.

```clojure
(require '[argparse.core :as a])
(doseq [[sym v] (sort-by key (ns-publics 'argparse.core))]
  (println (str "argparse.core/" sym) (pr-str (:arglists (meta v)))))
(assert (= :missing-value
           (try (a/parse-args (a/add-argument {} "-x") ["-x" nil])
                (catch clojure.lang.ExceptionInfo e (:reason (ex-data e))))))
(assert (= {:a/b "v"} (a/parse-args (a/add-argument {} "--a/b") ["--a/b" "v"])))
(assert (= {:b "v"} (a/parse-args (a/add-argument {} "--a/b" :dest :a/b) ["--a/b" "v"])))
```
