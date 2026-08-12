# Indirect Reification of Global Constraints

## Problem

MiniZinc global constraints (`regular`, `cost_regular`, `table`, and graph
constraints) do not support reification — they cannot appear inside
`introduced_var = expr` assignments. When they do, MiniZinc aborts with:

    Error: evaluation error: Abort: Reified regular constraint is not supported

Igor's flattener (`conjuctive-flattening`) already prevents *direct*
reification: nodes implementing `IInclude` are preserved in
`update-sub-map` and never assigned to introduced variables.

However, **indirect reification** occurs when an `IInclude` node is a
child of a non-`IInclude` node that itself gets substituted. Example:

```clojure
;; This triggers the bug:
(i/witness
  (i/and
    (i/and (i/regular vars dfa)   ;; <-- inner and is NOT IInclude
           other-constraint)       ;;     so it gets substituted
    more-constraints))
```

The flattener processes the inner `(and regular other)` and sees it is
not `IInclude`, so it substitutes it: `introduced_var = (and regular other)`.
This equality reifies the `regular` inside it. MiniZinc aborts.

## Reproducing the bug (before fix)

```clojure
(require '[routaverra.igor :as i])

(let [vars (vec (repeatedly 4 #(i/fresh-int #{0 1})))
      dfa {:states 2 :alphabet #{0 1}
           :transitions [{0 0, 1 1} {0 0}]
           :start 0 :accept #{0 1}}
      ;; Nested: regular inside an inner (and ...) — triggers indirect reification
      inner (i/and (i/regular vars dfa)
                   (i/= (first vars) 1))
      outer (i/and inner (i/= (last vars) 0))]
  (i/witness outer))
;; => throws "Reified regular constraint is not supported"
```

The same constraint expressed as a flat conjunction works:

```clojure
(let [vars (vec (repeatedly 4 #(i/fresh-int #{0 1})))
      dfa {:states 2 :alphabet #{0 1}
           :transitions [{0 0, 1 1} {0 0}]
           :start 0 :accept #{0 1}}]
  (i/witness (i/and (i/regular vars dfa)
                    (i/= (first vars) 1)
                    (i/= (last vars) 0))))
;; => works
```

## Fix

In `update-sub-map`, also preserve a node if any of its direct children
(`(:argv node)`) implement `IInclude`. This prevents the parent from being
substituted, which would indirectly reify the `IInclude` child.

```clojure
;; In update-sub-map, add to the preserve? check:
(some #(satisfies? protocols/IInclude %) (:argv node))
```

## After fix

Both the nested and flat forms should produce identical results:

```clojure
;; Nested — previously broken, now works
(let [vars (vec (repeatedly 4 #(i/fresh-int #{0 1})))
      dfa {:states 2 :alphabet #{0 1}
           :transitions [{0 0, 1 1} {0 0}]
           :start 0 :accept #{0 1}}
      inner (i/and (i/regular vars dfa)
                   (i/= (first vars) 1))
      outer (i/and inner (i/= (last vars) 0))
      sol (i/witness outer)]
  [(sol (first vars)) (sol (last vars))])
;; => [1 0]
```

## Test coverage

See `test/routaverra/igor/extensional_test.clj`:
- `regular-nested-and-test` — verifies nested conjunction with regular solves correctly
- `table-nested-and-test` — same for table
