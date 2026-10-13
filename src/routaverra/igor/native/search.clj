;; # Search
;;
;; Propagation alone usually doesn't solve a problem. It tightens
;; domains until no propagator can do more, but the resulting store
;; often still has unassigned variables. At that point the solver has
;; to *guess*: pick a variable, pick a candidate value, try it, and be
;; ready to backtrack.
;;
;; This file implements depth-first search with propagation at every
;; node. The shape is:
;;
;; 1. If the store is `::failed`, this branch hit a contradiction.
;;    Bail.
;; 2. If every variable is assigned, this branch is a solution.
;;    Return it.
;; 3. Otherwise pick an unassigned variable, split its domain into two
;;    children, and recurse on each in turn.
;;
;; Branching is just `assoc`: each child gets a structurally-shared
;; variant of the parent store. There's no `Space::clone()`, no trail
;; of undo records, no manual recomputation. Clojure's persistent data
;; structures handle the bookkeeping that Gecode does by hand.

(ns routaverra.igor.native.search
  (:require [clojure.set]
            [routaverra.igor.native.domains :as domains]
            [routaverra.igor.native.fixpoint :as fixpoint]
            [routaverra.igor.api :as api]))

;; ## all-assigned?
;;
;; A solution is a store where every decision has a single-value
;; domain. The check walks the decision keys (not the store keys),
;; since the store may include introduced flatten-time variables that
;; don't need to be fully assigned for the user-facing answer to be
;; valid.

(defn all-assigned?
  "Check if all decisions in the store are assigned (domain size 1)."
  [store merged-decisions]
  (every? (fn [decision]
            (domains/assigned? (get store decision)))
          (keys merged-decisions)))

;; ## select-variable
;;
;; Among the unassigned variables, pick the one with the smallest
;; remaining domain. Two intuitions explain why this is a good default.
;;
;; First, failure should happen early. If a branch is going to fail,
;; the solver wants to discover that as close to the root of the
;; search tree as possible, so the failure prunes a small subtree
;; instead of a large one. The most-constrained variable is the most
;; likely to trigger a failure on the next assignment.
;;
;; Second, branching factor should be small. A two-value domain forks
;; into two children; a ten-value domain forks ten ways. Smaller
;; domains keep the search tree narrow.
;;
;; For set variables, the "size" being minimized is the number of
;; *undecided* elements (`LUB \ GLB`). Same intuition: prefer the
;; variable closest to being decided.

(defn select-variable
  "First-fail heuristic: select unassigned variable with smallest domain.
   For integer variables, domain-size is the number of possible values.
   For set variables, domain-size is the number of undecided elements."
  [store merged-decisions]
  (->> (keys merged-decisions)
       (remove #(domains/assigned? (get store %)))
       (apply min-key #(let [d (get store %)]
                         (if (instance? routaverra.igor.native.domains.SetDomain d)
                           ;; For sets: number of undecided elements
                           (domains/domain-size d)
                           ;; For integers: domain size
                           (domains/domain-size d))))))

(defn- set-domain? [d] (instance? routaverra.igor.native.domains.SetDomain d))

;; ## branch
;;
;; Given a variable, produce two child stores that together cover
;; every value the parent could have taken. The split has to be
;; **complete** (every value of the parent appears in some child) and
;; **disjoint enough to make progress** (each child is strictly
;; tighter than the parent).
;;
;; For integer variables, branch 1 assigns the variable to its current
;; minimum; branch 2 removes that minimum from the domain. `min ∈
;; child-1` and `min ∉ child-2`; every other value is still possible
;; in child-2. Together they exhaust the parent.
;;
;; For set variables, pick any undecided element and either force it
;; into the GLB (branch 1) or out of the LUB (branch 2). The same
;; completeness argument applies element-by-element.
;;
;; Each branch returns `[child-store {var events}]` so the caller
;; knows which events to feed into `events->queue` to wake the right
;; propagators after the split. A branch that produces an empty domain
;; returns `::failed` immediately and never gets propagated.

(defn branch
  "Create two branches for a variable. For integer variables: assign min value
   vs remove it. For set variables: require an undecided element vs exclude it.
   Returns [[store1 events1] [store2 events2]] where each may be ::failed."
  [store var]
  (let [d (get store var)]
    (if (set-domain? d)
      ;; Set variable: pick first undecided element
      (let [undecided (first (clojure.set/difference (:lub d) (:glb d)))
            ;; Branch 1: require element (add to GLB)
            r1 (domains/set-require d undecided)
            b1 (if (= r1 ::domains/failed)
                 ::domains/failed
                 (let [[new-d events] r1]
                   [(assoc store var new-d) {var events}]))
            ;; Branch 2: exclude element (remove from LUB)
            r2 (domains/set-exclude d undecided)
            b2 (if (= r2 ::domains/failed)
                 ::domains/failed
                 (let [[new-d events] r2]
                   [(assoc store var new-d) {var events}]))]
        [b1 b2])
      ;; Integer variable: assign min vs remove min
      (let [val (domains/domain-min d)
            ;; Branch 1: assign var = val
            r1 (domains/intersect-domain d (domains/make-singleton val))
            b1 (if (= r1 ::domains/failed)
                 ::domains/failed
                 (let [[new-d events] r1]
                   [(assoc store var new-d) {var events}]))
            ;; Branch 2: remove val
            r2 (domains/remove-value d val)
            b2 (if (= r2 ::domains/failed)
                 ::domains/failed
                 (let [[new-d events] r2]
                   [(assoc store var new-d) {var events}]))]
        [b1 b2]))))

;; ## propagate-branch
;;
;; Branching changes one variable; that change might unlock more
;; narrowing through propagation. `propagate-branch` runs the fixpoint
;; loop on the child store, seeded only with the propagators that
;; subscribe to the events the split actually emitted. That's more
;; efficient than re-running every propagator from scratch: most of
;; the store is unchanged, so most propagators have nothing new to do.

(defn- propagate-branch
  "Propagate a branch result. Returns store or ::failed."
  [propagators subscriptions branch-result]
  (if (= branch-result ::domains/failed)
    ::domains/failed
    (let [[store events] branch-result
          queue (fixpoint/events->queue events subscriptions propagators)]
      (fixpoint/propagate-fixpoint propagators store queue subscriptions))))

;; ## solve-dfs
;;
;; The whole search is this five-line conditional, recursing on each
;; branch. `or` short-circuits as soon as one branch returns a
;; non-nil solution, so the tree is walked depth-first, left to
;; right, and stops on the first solution found.
;;
;; Both branches share the parent's structure through the immutable
;; store. Backtracking from branch 1 to branch 2 is automatic: branch
;; 1's store goes out of scope, and branch 2 is computed from the
;; original `store`, not from branch 1's leftovers. This is the
;; property that justified the immutable-domain decisions back in
;; `domains.clj`.

(defn solve-dfs
  "Depth-first search. Returns a fully-assigned store or nil."
  [propagators store subscriptions merged-decisions]
  (cond
    (= store ::domains/failed) nil
    (all-assigned? store merged-decisions) store
    :else
    (let [var (select-variable store merged-decisions)
          [b1 b2] (branch store var)]
      (or (let [store1 (propagate-branch propagators subscriptions b1)]
            (when-not (= store1 ::domains/failed)
              (solve-dfs propagators store1 subscriptions merged-decisions)))
          (let [store2 (propagate-branch propagators subscriptions b2)]
            (when-not (= store2 ::domains/failed)
              (solve-dfs propagators store2 subscriptions merged-decisions)))))))

;; A worked search trace. The two propagators from `fixpoint.clj`
;; (y ≥ 3, x = y) get reused, plus a third propagator forcing x ≤ 4
;; so a single solution exists.

(def prop-x-max-4
  {:vars #{:x}
   :events {:x #{:bounds}}
   :priority 1
   :propagate-fn
   (fn [store]
     (let [result (domains/restrict-max (get store :x) 4)]
       (if (= result ::domains/failed)
         ::domains/failed
         (assoc store :x (first result)))))})

;; The three propagators converge to x:[3..4], y:[3..4] under
;; propagation alone, but neither variable is assigned yet, so search
;; has to pick. With first-fail (smallest domain wins, ties broken by
;; iteration order) the solver branches on `:x`, tries `x = 3` first,
;; propagates to a full solution, and stops.

(def example-decisions
  {:x nil :y nil}) ;; values irrelevant; only keys are inspected

(let [props [fixpoint/prop-y-min-3 fixpoint/prop-x-eq-y prop-x-max-4]
      subs (fixpoint/build-subscriptions props)
      store (fixpoint/propagate-fixpoint
             props
             {:x (domains/->IntervalDomain 0 9)
              :y (domains/->IntervalDomain 0 9)}
             (fixpoint/initial-queue props)
             subs)]
  (solve-dfs props store subs example-decisions))

;; ## solve-all-dfs and solve-optimize
;;
;; Two variations on the same theme.
;;
;; `solve-all-dfs` doesn't stop on the first hit; it concatenates
;; solutions from both branches. The shape is identical except for the
;; `or` becoming `(into sols1 sols2)`.
;;
;; `solve-optimize` is **branch and bound**: find any solution, record
;; its objective value, then add a constraint that the objective must
;; be strictly better, and search again. The bound tightens
;; monotonically; when no further-better solution exists, the last
;; solution found is the optimum.

(defn solve-all-dfs
  "Find all solutions via DFS. Returns vector of fully-assigned stores."
  [propagators store subscriptions merged-decisions]
  (cond
    (= store ::domains/failed) []
    (all-assigned? store merged-decisions) [store]
    :else
    (let [var (select-variable store merged-decisions)
          [b1 b2] (branch store var)
          store1 (propagate-branch propagators subscriptions b1)
          sols1 (if (= store1 ::domains/failed)
                  []
                  (solve-all-dfs propagators store1 subscriptions merged-decisions))
          store2 (propagate-branch propagators subscriptions b2)
          sols2 (if (= store2 ::domains/failed)
                  []
                  (solve-all-dfs propagators store2 subscriptions merged-decisions))]
      (into sols1 sols2))))

(defn solve-optimize
  "Branch-and-bound optimization. Returns best fully-assigned store or nil."
  [propagators store subscriptions objective-var direction merged-decisions]
  (loop [store store
         best nil]
    (let [sol (solve-dfs propagators store subscriptions merged-decisions)]
      (if (nil? sol)
        best
        (let [obj-val (domains/domain-min (get sol objective-var))
              bound-result (case direction
                             :minimize (domains/restrict-max (get store objective-var) (dec obj-val))
                             :maximize (domains/restrict-min (get store objective-var) (inc obj-val)))]
          (if (= bound-result ::domains/failed)
            sol
            (let [[new-obj-d obj-events] bound-result
                  bound-store (assoc store objective-var new-obj-d)
                  events {objective-var obj-events}
                  queue (fixpoint/events->queue events subscriptions propagators)
                  bound-store (fixpoint/propagate-fixpoint propagators bound-store queue subscriptions)]
              (if (= bound-store ::domains/failed)
                sol
                (recur bound-store sol)))))))))
