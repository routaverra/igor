;; # Domains
;;
;; A *domain* is the set of values a decision variable might still take
;; at a given point in the search. The engine is built around narrowing
;; domains: every propagator looks at the current domains of the
;; variables it cares about and tightens them.
;;
;; Three properties of this representation matter for the rest of the
;; system.
;;
;; 1. **Immutable.** Every operation returns a *new* domain, leaving the
;;    original intact. That is what makes branching during search cheap
;;    (see `search.clj`); child stores share structure with the parent
;;    instead of being copied or trailed.
;; 2. **Events as return values.** Narrowing operations don't fire
;;    callbacks or mutate a queue. They return `[new-domain events]`,
;;    and the fixpoint loop in `fixpoint.clj` routes those events to
;;    subscribed propagators.
;; 3. **Failure is a value.** `::failed` is a distinguished return,
;;    never an exception. Dead branches need to be cheap to discard
;;    during search, and exception unwinding on every contradiction
;;    would not be cheap.
;;
;; See `native/README.md` for the architectural picture and the Gecode
;; correspondence table. The propagator architecture this file's data
;; shapes serve is documented in Schulte & Tack's *Modeling and
;; Programming with Gecode* (Chapter 4, "Propagators"). The three-domain
;; split (interval / enumerated / set) mirrors Gecode's `IntVarImp`,
;; `IntSet`, and `SetVarImp` representations in
;; `refs/gecode/gecode/int/var-imp/` and `refs/gecode/gecode/set/`.

(ns routaverra.igor.native.domains
  (:require [clojure.set]))

;; ## The IDomain protocol
;;
;; The minimum surface every domain implementation has to provide.
;; Inspection methods (`domain-min`, `domain-max`, `domain-size`,
;; `assigned?`, `contains-value?`, `domain-values`) are pure reads.
;; Narrowing methods (`remove-value`, `restrict-min`, `restrict-max`)
;; each return `[new-domain events]` or `::failed`.
;;
;; The `events` set is a subset of `#{:assigned :bounds :domain}`. See
;; the events section in `fixpoint.clj` for what each event type means
;; to the scheduler.

(defprotocol IDomain
  (domain-min [d])
  (domain-max [d])
  (domain-size [d])
  (assigned? [d])
  (contains-value? [d v])
  (remove-value [d v])
  (restrict-min [d new-min])
  (restrict-max [d new-max])
  (domain-values [d]))

;; ## IntervalDomain
;;
;; A contiguous integer range `[lo, hi]`. Every operation is O(1): the
;; bounds and size are direct field reads, and narrowing reduces to
;; integer comparison. Most integer variables use this domain.
;;
;; `restrict-min` below illustrates the three-way return pattern that
;; recurs everywhere in the codebase. A contradiction returns
;; `::failed` (the new minimum exceeds the current maximum, so no
;; value remains). A no-op returns `[d #{}]` with no events; returning
;; the original `d` (not a copy) lets the fixpoint loop's
;; `compute-events` step short-circuit on identity. A real narrowing
;; returns `[new-d events]`, including `:assigned` in the event set iff
;; the narrowing pinned the domain to a single value. That `:assigned`
;; flag is what wakes up `!=` propagators.

;; IntervalDomain: bounds-consistent integer domain [min, max]
(defrecord IntervalDomain [lo hi]
  IDomain
  (domain-min [_] lo)
  (domain-max [_] hi)
  (domain-size [_] (inc (- hi lo)))
  (assigned? [_] (= lo hi))
  (contains-value? [_ v] (and (>= v lo) (<= v hi)))
  (remove-value [d v]
    (cond
      (or (< v lo) (> v hi)) [d #{}]
      (= lo hi) ::failed
      (= v lo) [(->IntervalDomain (inc lo) hi)
                 (if (= (inc lo) hi) #{:assigned :bounds} #{:bounds})]
      (= v hi) [(->IntervalDomain lo (dec hi))
                 (if (= lo (dec hi)) #{:assigned :bounds} #{:bounds})]
      :else [d #{}])) ;; interior removal is no-op for IntervalDomain (bounds consistency)
  (restrict-min [d new-min]
    (let [new-min (max lo new-min)]
      (cond
        (> new-min hi) ::failed
        (= new-min lo) [d #{}]
        (= new-min hi) [(->IntervalDomain new-min new-min) #{:assigned :bounds}]
        :else [(->IntervalDomain new-min hi) #{:bounds}])))
  (restrict-max [d new-max]
    (let [new-max (min hi new-max)]
      (cond
        (< new-max lo) ::failed
        (= new-max hi) [d #{}]
        (= new-max lo) [(->IntervalDomain new-max new-max) #{:assigned :bounds}]
        :else [(->IntervalDomain lo new-max) #{:bounds}])))
  (domain-values [_] (range lo (inc hi))))

;; A worked trace of the three branches: narrowing, assigning, and
;; failing.

(restrict-min (->IntervalDomain 0 9) 3)

(restrict-min (->IntervalDomain 0 9) 9)

(restrict-min (->IntervalDomain 0 9) 10)

;; ### Why bounds consistency?
;;
;; `(remove-value d 3)` on an interval whose 3 lies in the interior is
;; a no-op. We don't track interior holes; the domain stays `[0..9]`.
;; This is "bounds consistency": narrow bounds aggressively, accept
;; that some impossible interior values remain in the formal domain.
;; For constraints where this loses too much pruning, the next domain
;; type takes over.

(remove-value (->IntervalDomain 0 9) 5)

;; ## EnumeratedDomain
;;
;; A sorted-set of explicit values. Used when a constraint actually
;; needs to remove specific interior values: an `=` propagator that
;; intersects two domains, or a `!=` once both sides are assigned.
;; Operations are O(log n) for membership and O(n) for bound-restrict
;; filtering, but the algorithmic precision is worth it when interior
;; holes change which propagators can run.

;; EnumeratedDomain: explicit sorted set of values (full domain consistency)
(defrecord EnumeratedDomain [values] ;; values is a sorted-set
  IDomain
  (domain-min [_] (first values))
  (domain-max [_] (if (instance? clojure.lang.Reversible values)
                    (first (rseq values))
                    (last (seq values))))
  (domain-size [_] (count values))
  (assigned? [_] (= 1 (count values)))
  (contains-value? [_ v] (contains? values v))
  (remove-value [d v]
    (if-not (contains? values v)
      [d #{}]
      (let [new-vals (disj values v)]
        (if (empty? new-vals)
          ::failed
          (let [events (cond-> #{:domain}
                         (= 1 (count new-vals)) (conj :assigned)
                         (or (= v (first values))
                             (= v (domain-max d))) (conj :bounds))]
            [(->EnumeratedDomain new-vals) events])))))
  (restrict-min [d new-min]
    (let [new-vals (into (sorted-set) (filter #(>= % new-min)) values)]
      (cond
        (empty? new-vals) ::failed
        (= new-vals values) [d #{}]
        :else (let [events (cond-> #{:bounds :domain}
                             (= 1 (count new-vals)) (conj :assigned))]
                [(->EnumeratedDomain new-vals) events]))))
  (restrict-max [d new-max]
    (let [new-vals (into (sorted-set) (filter #(<= % new-max)) values)]
      (cond
        (empty? new-vals) ::failed
        (= new-vals values) [d #{}]
        :else (let [events (cond-> #{:bounds :domain}
                             (= 1 (count new-vals)) (conj :assigned))]
                [(->EnumeratedDomain new-vals) events]))))
  (domain-values [_] (seq values)))

;; Removing an interior value fires only `:domain`:

(remove-value (->EnumeratedDomain (sorted-set 1 2 3 4 5)) 3)

;; Removing an extreme fires `:bounds` and `:domain` together.
;; Bounds-only subscribers (e.g. `<` propagators) need to know the
;; lower bound shifted; a `!=` subscriber to the same variable wakes up
;; only if the result is a single value.

(remove-value (->EnumeratedDomain (sorted-set 1 2 3 4 5)) 1)

;; ## intersect-domain
;;
;; The cross-type narrower. Given two domains, produce their
;; intersection. If either side is enumerated the result is enumerated
;; (intervals can't represent holes); otherwise both are intervals and
;; we intersect bounds. This is what `=` and `=`-flavored propagators
;; use to merge two variables' domains into one.

(defn intersect-domain
  "Intersect two domains. Returns [new-domain events] or ::failed."
  [d1 d2]
  (let [new-lo (max (domain-min d1) (domain-min d2))
        new-hi (min (domain-max d1) (domain-max d2))]
    (if (> new-lo new-hi)
      ::failed
      ;; If either is enumerated, do set intersection
      (if (or (instance? EnumeratedDomain d1) (instance? EnumeratedDomain d2))
        (let [vals1 (if (instance? EnumeratedDomain d1) (:values d1) (apply sorted-set (domain-values d1)))
              vals2 (if (instance? EnumeratedDomain d2) (:values d2) (apply sorted-set (domain-values d2)))
              new-vals (clojure.set/intersection vals1 vals2)]
          (if (empty? new-vals)
            ::failed
            (let [new-d (->EnumeratedDomain new-vals)
                  events (cond-> #{}
                           (= 1 (count new-vals)) (conj :assigned)
                           (or (not= (first new-vals) (domain-min d1))
                               (not= (first (rseq new-vals)) (domain-max d1))) (conj :bounds)
                           (not= (count new-vals) (domain-size d1)) (conj :domain))]
              [new-d events])))
        ;; Both intervals
        (let [new-d (->IntervalDomain new-lo new-hi)
              events (cond-> #{}
                       (= new-lo new-hi) (conj :assigned)
                       (or (not= new-lo (domain-min d1))
                           (not= new-hi (domain-max d1))) (conj :bounds))]
          (if (empty? events)
            [d1 #{}]
            [new-d events]))))))

(intersect-domain (->IntervalDomain 0 9) (->IntervalDomain 5 12))

(intersect-domain (->IntervalDomain 0 4) (->IntervalDomain 5 9))

(defn make-singleton
  "Create a domain containing a single value."
  [v]
  (->IntervalDomain v v))

;; ## SetDomain
;;
;; Where integer domains track "which value am I", set domains track
;; "which subset am I". The representation uses two bounds at once.
;; The GLB (greatest lower bound) holds elements that *must* be in the
;; final set; it starts empty and grows monotonically. The LUB (least
;; upper bound) holds elements that *may* be in the final set; it
;; starts as the universe and shrinks monotonically.
;;
;; Every legal value the variable could still take is some superset of
;; GLB and subset of LUB. When GLB equals LUB the variable is
;; assigned. The "undecided" elements are exactly `LUB \ GLB`.
;;
;; Set narrowing produces two new event types. `:glb-change` fires
;; when the GLB grows (an element was forced in); `:lub-change` fires
;; when the LUB shrinks (an element was forced out). The base IDomain
;; operations are mostly not-applicable; the helpers `set-require`,
;; `set-exclude`, and friends below cover the natural set-domain moves.

(defrecord SetDomain [glb lub] ;; both sorted-sets
  IDomain
  ;; IDomain methods adapted for sets: domain-min/max/size refer to
  ;; the number of undecided elements (for search heuristics)
  (domain-min [_] (count glb))    ;; not meaningful as "min value", but satisfies protocol
  (domain-max [_] (count lub))
  (domain-size [_] (count (clojure.set/difference lub glb))) ;; undecided elements
  (assigned? [_] (= glb lub))
  (contains-value? [_ v] (contains? lub v))
  (remove-value [d v]
    ;; Remove v from LUB (exclude element)
    (if (not (contains? lub v))
      [d #{}]
      (if (contains? glb v)
        ::failed ;; can't remove a required element
        (let [new-lub (disj lub v)]
          [(->SetDomain glb new-lub)
           #{:lub-change}]))))
  (restrict-min [d _] [d #{}]) ;; not applicable to sets
  (restrict-max [d _] [d #{}]) ;; not applicable to sets
  (domain-values [_] (seq lub)))  ;; all possible elements

(defn set-require
  "Add element v to GLB (require it in the set).
   Returns [new-domain events] or ::failed."
  [^SetDomain d v]
  (if (contains? (:glb d) v)
    [d #{}] ;; already required
    (if (not (contains? (:lub d) v))
      ::failed ;; can't require an element not in LUB
      (let [new-glb (conj (:glb d) v)
            new-d (->SetDomain new-glb (:lub d))
            events (cond-> #{:glb-change}
                     (= new-glb (:lub d)) (conj :assigned))]
        [new-d events]))))

(defn set-exclude
  "Remove element v from LUB (exclude it from the set).
   Returns [new-domain events] or ::failed."
  [^SetDomain d v]
  (remove-value d v))

;; A small set-domain trace. Start with an empty GLB and a four-element
;; universe, then force one element in and one out.

(def example-set (->SetDomain (sorted-set) (sorted-set 1 2 3 4)))

(set-require example-set 2)

(set-exclude example-set 3)

;; The remaining helpers (`set-require-all`, `set-restrict-lub`,
;; `set-assigned-value`) are convenience wrappers over these primitives
;; and follow the same `[new-d events]` / `::failed` shape.

(defn set-require-all
  "Add all elements from required-set to GLB.
   Returns [new-domain events] or ::failed."
  [^SetDomain d required-set]
  (reduce (fn [[d events] v]
            (let [result (set-require d v)]
              (if (= result ::failed)
                (reduced ::failed)
                (let [[new-d new-events] result]
                  [new-d (into events new-events)]))))
          [d #{}]
          required-set))

(defn set-restrict-lub
  "Restrict LUB to at most the given set (remove elements not in allowed).
   Returns [new-domain events] or ::failed."
  [^SetDomain d allowed-set]
  (let [to-remove (clojure.set/difference (:lub d) allowed-set)]
    (if (empty? to-remove)
      [d #{}]
      ;; Check that we're not removing required elements
      (if (seq (clojure.set/intersection (:glb d) to-remove))
        ::failed
        (let [new-lub (clojure.set/intersection (:lub d) allowed-set)
              new-d (->SetDomain (:glb d) new-lub)
              events (cond-> #{:lub-change}
                       (= (:glb d) new-lub) (conj :assigned))]
          [new-d events])))))

(defn set-assigned-value
  "Get the assigned value of a set domain (GLB, which equals LUB when assigned)."
  [^SetDomain d]
  (:glb d))
