;; # Engine
;;
;; The public entry point of the native backend. By the time control
;; reaches `solve-native`, the user's constraint expression has already
;; been through the shared front-end in `solver.clj`: type-inferred,
;; expanded (n-ary forms broken into binary, predicates rewritten as
;; arithmetic), conjunctively flattened (every nested expression
;; hoisted out into a defining equality on an introduced variable), and
;; split into a model with `:constraints`, `:merged-decisions`, and
;; `:merged-bindings`. See `native/README.md` for the pipeline picture.
;;
;; The engine's job, in five steps:
;;
;; 1. `make-store` turns each decision and its binding into a starting
;;    domain.
;; 2. `compile-constraint` (in `propagators.clj`) turns each constraint
;;    term into one or more propagator maps.
;; 3. `build-subscriptions` (in `fixpoint.clj`) builds the reverse
;;    index from those propagators.
;; 4. `propagate-fixpoint` runs the initial fixpoint to narrow domains
;;    as far as propagation alone allows.
;; 5. `solve-dfs`, `solve-all-dfs`, or `solve-optimize` (in
;;    `search.clj`) searches to a solution, all solutions, or an
;;    optimum.
;;
;; Finally `extract-solution` turns the assigned-domain store back
;; into the `{Decision → value}` map the user expects, undoing the
;; booleans-as-integers and keywords-as-integers encodings.

(ns routaverra.igor.native.engine
  (:require [routaverra.igor.native.domains :as domains]
            [routaverra.igor.native.fixpoint :as fixpoint]
            [routaverra.igor.native.propagators :as propagators]
            [routaverra.igor.native.search :as search]
            [routaverra.igor.api :as api]
            [routaverra.igor.types :as types]
            [clojure.core.async :as async]))

;; ## make-store
;;
;; Each decision becomes an entry in the store. The chosen domain
;; depends on the decision's *type* and its *binding* (the
;; user-supplied set of allowed values, if any). Three encoding
;; decisions show up here that recur throughout the codebase.
;;
;; **Booleans become `IntervalDomain 0 1`.** `false` and `true`
;; round-trip as `0` and `1`. Boolean and arithmetic propagators share
;; the same domain machinery, and reified comparisons (`b ↔ x > y`)
;; are just arithmetic on b's `{0,1}` domain.
;;
;; **Keywords become integer indices.** A bidirectional map built up
;; front (`build-keyword-map`) gives every keyword a stable integer
;; identity. Keyword-typed decisions become `EnumeratedDomain`s of
;; those indices.
;;
;; **Sets become `SetDomain` with GLB and LUB.** GLB starts empty,
;; LUB starts as the binding (or, for unbound introduced sets, as the
;; union of all bound LUBs in the problem; see `solve-native-sync` for
;; that fix-up step).
;;
;; A numeric domain that's a contiguous integer run becomes an
;; `IntervalDomain`; otherwise it's an `EnumeratedDomain`. The choice
;; is a one-time decision per variable. A domain may promote from
;; interval to enumerated later if a propagator removes an interior
;; value.

(defn contiguous-range?
  "Returns true if the sorted-set forms a contiguous integer range."
  [s]
  (and (seq s)
       (every? integer? s)
       (= (count s) (inc (- (long (last (seq s))) (long (first s)))))))

(defn build-keyword-map
  "Build a bidirectional keyword<->integer mapping from the set of keywords."
  [all-keywords]
  (when (seq all-keywords)
    (let [sorted-kws (vec (sort all-keywords))]
      {:kw->int (into {} (map-indexed (fn [i kw] [kw i]) sorted-kws))
       :int->kw (into {} (map-indexed (fn [i kw] [i kw]) sorted-kws))})))

(defn make-store
  "Build the initial store from merged decisions and bindings.
   Returns {Decision -> domain}."
  [merged-decisions merged-bindings kw-map]
  (reduce-kv
   (fn [store decision domain-map]
     (let [type (types/domain->type domain-map)
           binding (get merged-bindings decision)
           binding-set (api/binding-set binding)]
       (assoc store decision
              (cond
                (= type types/Bool)
                (domains/->IntervalDomain 0 1)

                (= type types/Keyword)
                (if (and binding-set kw-map)
                  (let [kw->int (:kw->int kw-map)
                        int-vals (into (sorted-set) (map kw->int) binding-set)]
                    (domains/->EnumeratedDomain int-vals))
                  (let [n (count (:kw->int kw-map))]
                    (domains/->IntervalDomain 0 (dec n))))

                (= type types/Set)
                (if binding-set
                  ;; GLB starts empty, LUB starts with all possible elements
                  (let [elements (into (sorted-set) (filter integer?) binding-set)]
                    (domains/->SetDomain (sorted-set) elements))
                  ;; Unbound set (introduced by set flattening) — start with empty GLB
                  ;; LUB will be narrowed by propagation; use a placeholder that gets
                  ;; replaced after the full store is built
                  (if (api/impl-decision? decision)
                    (domains/->SetDomain (sorted-set) (sorted-set))
                    (throw (ex-info (str "Unbound set decision: " (:id decision))
                                   {:decision decision}))))

                (= type types/Numeric)
                (if binding-set
                  (let [nums (into (sorted-set) (filter integer?) binding-set)]
                    (if (contiguous-range? nums)
                      (domains/->IntervalDomain (first nums) (last (seq nums)))
                      (domains/->EnumeratedDomain nums)))
                  (if (or (api/impl-decision? decision) (api/lexical-decision? decision))
                    (domains/->IntervalDomain -10000000 10000000)
                    (throw (ex-info (str "Unbound numeric decision: " (:id decision))
                                   {:decision decision}))))))))
   {}
   merged-decisions))

;; ## extract-solution
;;
;; The inverse of `make-store`'s encoding. By the time this runs,
;; search has guaranteed `all-assigned?`, so each decision's domain is
;; a single value. That value becomes the user-visible answer: numeric
;; via `domain-min` directly; boolean via `(not= 0 (domain-min d))`,
;; undoing the 0/1 encoding; keyword via `int->kw` lookup; set as the
;; GLB (which equals the LUB once assigned).
;;
;; Implementation-introduced decisions (`api/impl-decision?`,
;; intermediates from flattening) are filtered out. The user never
;; saw them go in, and shouldn't see them come back.

(defn extract-solution
  "Extract a {Decision -> value} solution from a fully-assigned store."
  [store merged-decisions kw-map]
  (let [int->kw (when kw-map (:int->kw kw-map))]
    (reduce-kv
     (fn [sol decision domain-map]
       (if (api/impl-decision? decision)
         sol
         (let [type (types/domain->type domain-map)
               d (get store decision)]
           (assoc sol decision
                  (case type
                    ::types/numeric (domains/domain-min d)
                    ::types/boolean (not= 0 (domains/domain-min d))
                    ::types/keyword (get int->kw (domains/domain-min d))
                    ::types/set (domains/set-assigned-value d)
                    (domains/domain-min d))))))
     {}
     merged-decisions)))

;; ## solve-native-sync
;;
;; Where the four files come together. Reading top to bottom:
;;
;; 1. Build the keyword bidirectional map and the initial store.
;; 2. Patch unbound introduced set decisions: their LUB starts empty,
;;    so it gets replaced with the union of all *bound* set LUBs in
;;    the problem. Without this step a set-flattening intermediate
;;    could never receive elements and propagation would be inert.
;; 3. Compile every constraint term into propagator maps via
;;    `propagators/compile-constraint`. The result is a flat vector;
;;    each propagator is indexed by its position in this vector.
;; 4. Build the subscription reverse index from those propagators.
;; 5. Run the initial fixpoint. Every propagator gets one chance to
;;    fire, and propagation rolls until no propagator can do more.
;; 6. Dispatch to the right search routine based on `opts`. `:all?`
;;    runs `solve-all-dfs`; an `objective-var` plus `direction` runs
;;    `solve-optimize` (branch-and-bound); otherwise `solve-dfs`
;;    finds the first solution.
;; 7. Run `extract-solution` on whatever search returned.
;;
;; The whole solver (domains, fixpoint, search, and this dispatch)
;; comes in around 600 lines of pure Clojure. Most of the bulk is in
;; `propagators.clj`, which compiles the dozens of supported
;; constraint types into propagator maps. The four files in this
;; narrative arc are the core; everything else slots into the
;; `compile-constraint` multimethod.

(defn solve-native-sync
  "Synchronous native solve. Returns solution(s) depending on opts."
  [{:keys [all?] :as opts}
   {:keys [constraints merged-decisions merged-bindings
           objective-var direction all-keywords] :as model}]
  (let [kw-map (build-keyword-map all-keywords)
        store (make-store merged-decisions merged-bindings kw-map)
        ;; Introduced set decisions start with empty LUBs. Give them the
        ;; union of all bound set variables' LUBs so propagation can narrow.
        universal-lub (reduce-kv (fn [acc _ d]
                                   (if (and (instance? routaverra.igor.native.domains.SetDomain d)
                                            (seq (:lub d)))
                                     (into acc (:lub d))
                                     acc))
                                 (sorted-set) store)
        store (reduce-kv (fn [s dec d]
                           (if (and (instance? routaverra.igor.native.domains.SetDomain d)
                                    (empty? (:lub d)))
                             (assoc s dec (domains/->SetDomain (sorted-set) universal-lub))
                             s))
                         store store)
        propagators (vec (mapcat #(propagators/compile-constraint % kw-map) constraints))
        subscriptions (fixpoint/build-subscriptions propagators)
        store (fixpoint/propagate-fixpoint propagators store (fixpoint/initial-queue propagators) subscriptions)]
    (when-not (= store ::domains/failed)
      (cond
        all?
        (let [solutions (search/solve-all-dfs propagators store subscriptions merged-decisions)]
          (mapv #(extract-solution % merged-decisions kw-map) solutions))

        (and objective-var direction)
        (when-let [solution (search/solve-optimize propagators store subscriptions
                                                   objective-var direction merged-decisions)]
          (extract-solution solution merged-decisions kw-map))

        :else
        (when-let [solution (search/solve-dfs propagators store subscriptions merged-decisions)]
          (extract-solution solution merged-decisions kw-map))))))

(defn solve-native
  "Native constraint solver entry point. Handles sync and async modes."
  [{:keys [async? all?] :as opts} model]
  (if async?
    (let [ch (async/chan (if all? 100 1))]
      (future
        (try
          (let [result (solve-native-sync opts model)]
            (if all?
              (doseq [sol result]
                (async/>!! ch sol))
              (when result
                (async/>!! ch result))))
          (catch Exception _))
        (async/close! ch))
      ch)
    (solve-native-sync opts model)))

;; ## End-to-end
;;
;; The public API never has the user touch the model directly.
;; `routaverra.igor` builds it from a constraint expression and hands
;; it down. To see the whole pipeline running, evaluate the form below
;; in the REPL. (It isn't a top-level expression here because
;; requiring `routaverra.igor` from inside one of its own backends
;; would create a load-time cycle.)
;;
;; ```clojure
;; (require '[routaverra.igor :as i])
;; (i/satisfy
;;   (let [x (i/fresh-numeric)
;;         y (i/fresh-numeric)
;;         z (i/fresh-numeric)]
;;     (i/and
;;       (i/in x #{1 2 3 4 5})
;;       (i/in y #{1 2 3 4 5})
;;       (i/in z #{1 2 3 4 5})
;;       (i/= z (i/+ x y))
;;       (i/> x y)))
;;   {:solver :native})
;; ;; => {x ..., y ..., z ...}  (one valid assignment)
;; ```
;;
;; What happens, in terms of the four files of this arc:
;;
;; 1. The shared front-end (`solver.clj`) flattens the expression.
;;    `(i/= z (i/+ x y))` becomes `z = impl1; impl1 = (+ x y)`, where
;;    `impl1` is an introduced numeric decision.
;; 2. `make-store` (this file) builds an `IntervalDomain` for each of
;;    `x`, `y`, `z`, and `impl1`.
;; 3. `compile-constraint` (`propagators.clj`) emits propagators for
;;    `>`, the in-set restrictions, the `+` definition, and the
;;    equality.
;; 4. `propagate-fixpoint` (`fixpoint.clj`) runs them to fixpoint. The
;;    plus and equality propagators tighten domains: `z`'s domain
;;    shrinks to those values reachable as a sum, `x` and `y`
;;    likewise.
;; 5. `solve-dfs` (`search.clj`) picks an unassigned variable
;;    (first-fail), branches, and recurses. Each branch re-runs the
;;    fixpoint over only the events it generated.
;; 6. `extract-solution` strips out the `impl1` intermediate and
;;    returns `{x ..., y ..., z ...}` to the user.
;;
;; The cross-backend test config (`tests-native.edn`) runs the entire
;; existing test suite against this pipeline by binding
;; `routaverra.igor/*solver*` to `:native`. That's the easiest way to
;; exercise everything end-to-end while developing. Every passing test
;; there is one more constraint family the native engine handles
;; correctly.
