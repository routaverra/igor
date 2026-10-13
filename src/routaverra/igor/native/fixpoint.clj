;; # The fixpoint loop
;;
;; Eighty-odd lines of Clojure that do the work Gecode dedicates an
;; entire `Space::propagate()` machinery to.
;;
;; The loop's job: given a queue of propagators that *might* be able to
;; tighten domains, run them, observe what they changed, wake up other
;; propagators that subscribed to those changes, and repeat until
;; either nothing more changes (the **fixpoint**) or some propagator
;; reports a contradiction.
;;
;; The loop juggles four pieces of data.
;;
;; The **store** is a Clojure map `{Decision → domain}`. No wrapper
;; type, no cleverness. Because it's a plain immutable map, the search
;; layer (in `search.clj`) can branch by handing each child a
;; slightly-different version with structural sharing.
;;
;; **Propagators** are plain maps with this shape:
;;
;; ```clojure
;; {:vars         #{decision-x decision-y}
;;  :events       {decision-x #{:bounds}
;;                 decision-y #{:bounds}}
;;  :priority     1
;;  :propagate-fn (fn [store] -> store' | ::domains/failed)}
;; ```
;;
;; The propagator declares which decisions it touches (`:vars`), which
;; events on each one should wake it up (`:events`), how cheap it is
;; (`:priority`, lower runs earlier), and how to actually propagate
;; (`:propagate-fn`). Cheap propagators run before expensive ones so
;; simple narrowings happen before any heavy reasoning kicks in.
;;
;; The **subscription index** is `{Decision → {event-type →
;; #{prop-indices}}}`, built once per call to the engine. The loop uses
;; it to look up "who needs to run when y's bounds change?"
;;
;; The **priority queue** is a `sorted-set` of `[priority prop-idx]`
;; pairs. Pulling the first element gives the cheapest propagator
;; waiting to run.

(ns routaverra.igor.native.fixpoint
  (:require [routaverra.igor.native.domains :as domains]))

;; ## compute-events
;;
;; Propagators don't tell the loop what they changed. They just return
;; a new store, and `compute-events` figures out, by comparing old and
;; new domains for each variable the propagator was supposed to touch,
;; which event types fired.
;;
;; This is a deliberate design choice. Propagator authors only have to
;; produce a new store; the loop is responsible for routing changes.
;; A propagator that doesn't actually tighten anything (a no-op
;; fixpoint) generates no events and wakes nothing up: the cheapest
;; possible round-trip.
;;
;; The three event types correspond to three useful coarsenings of
;; "what changed".
;;
;; `:assigned` fires when the domain narrowed to a single value. `!=`
;; propagators only need to act when one side is fully assigned, so
;; they subscribe to this and ignore everything else.
;;
;; `:bounds` fires when `domain-min` or `domain-max` shifted. Anything
;; doing bounds reasoning (`<`, `<=`, arithmetic) wants this.
;;
;; `:domain` fires when *any* value disappeared from the interior.
;; Only propagators that need full domain consistency (e.g. element,
;; table) subscribe.
;;
;; A single change can fire several events at once. Assigning a domain
;; to a single value also moves its bounds, so it fires `:assigned`,
;; `:bounds`, and (if the previous domain had multiple values)
;; `:domain` simultaneously.

(defn compute-events
  "Compare old and new domains for the given vars, return {Decision -> #{events}}."
  [old-store new-store vars]
  (persistent!
   (reduce
    (fn [acc v]
      (let [old-d (get old-store v)
            new-d (get new-store v)]
        (if (= old-d new-d)
          acc
          (let [events (cond-> #{}
                         (domains/assigned? new-d) (conj :assigned)
                         (or (not= (domains/domain-min old-d) (domains/domain-min new-d))
                             (not= (domains/domain-max old-d) (domains/domain-max new-d)))
                         (conj :bounds)
                         (not= (domains/domain-size old-d) (domains/domain-size new-d))
                         (conj :domain))]
            (if (seq events)
              (assoc! acc v events)
              acc)))))
    (transient {})
    vars)))

;; A worked diff. The keys here are keyword stand-ins for Decisions;
;; in the real engine they're Decision records, but `compute-events`
;; only needs equality and hashing.

(def store-before
  {:x (domains/->IntervalDomain 0 9)
   :y (domains/->IntervalDomain 0 9)})

(def store-after
  {:x (domains/->IntervalDomain 5 5) ;; got assigned
   :y (domains/->IntervalDomain 0 6)}) ;; max shrank

(compute-events store-before store-after [:x :y])

;; Note that `:domain` fired on `:y` even though we only shrank its
;; max. The domain *size* changed (from 10 values to 7), and
;; `compute-events` treats any size change as a `:domain` event.
;; Bounds-shifts on intervals count as size changes since the formal
;; set of values lost members.

;; ## build-subscriptions
;;
;; Each propagator's `:events` map is a forward index: "this propagator
;; cares about these events on these decisions." `build-subscriptions`
;; flips it into the reverse index the loop wants to query: "given a
;; decision and an event type, which propagators are interested?"

(defn build-subscriptions
  "Build reverse index: {Decision -> {event-type -> #{prop-indices}}}."
  [propagators]
  (reduce-kv
   (fn [subs idx prop]
     (reduce-kv
      (fn [subs decision events]
        (reduce
         (fn [subs evt]
           (update-in subs [decision evt] (fnil conj #{}) idx))
         subs
         events))
      subs
      (:events prop)))
   {}
   (vec propagators)))

;; Two example propagators. `prop-y-min-3` forces y ≥ 3.
;; `prop-x-eq-y` intersects the domains of x and y. The rest of the
;; file reuses both.

(def prop-y-min-3
  {:vars #{:y}
   :events {:y #{:bounds}}
   :priority 1
   :propagate-fn
   (fn [store]
     (let [result (domains/restrict-min (get store :y) 3)]
       (if (= result ::domains/failed)
         ::domains/failed
         (assoc store :y (first result)))))})

(def prop-x-eq-y
  {:vars #{:x :y}
   :events {:x #{:bounds}
            :y #{:bounds}}
   :priority 1
   :propagate-fn
   (fn [store]
     (let [result (domains/intersect-domain (get store :x) (get store :y))]
       (if (= result ::domains/failed)
         ::domains/failed
         (let [[new-d _] result]
           (-> store (assoc :x new-d) (assoc :y new-d))))))})

;; The subscription index for the two propagators above:

(build-subscriptions [prop-y-min-3 prop-x-eq-y])

;; Reading: any `:bounds` event on `:y` should wake propagators 0 and
;; 1; a `:bounds` event on `:x` should wake only propagator 1.

;; ## events->queue and initial-queue
;;
;; Events are first-class data; the queue is built from them by joining
;; against the subscription index. The queue itself is a `sorted-set`
;; of `[priority prop-idx]` pairs. `(first q)` gives the cheapest
;; waiting propagator; `disj` removes it.

(defn events->queue
  "Convert {Decision -> #{event-types}} into a priority queue of [priority prop-idx] entries."
  [events subscriptions propagators]
  (into (sorted-set)
        (for [[decision evt-set] events
              evt evt-set
              prop-idx (get-in subscriptions [decision evt] #{})]
          [(get-in propagators [prop-idx :priority] 0) prop-idx])))

(defn initial-queue
  "Enqueue all propagators for initial propagation."
  [propagators]
  (into (sorted-set)
        (map-indexed (fn [idx prop] [(:priority prop) idx]))
        propagators))

;; The initial queue for the two propagators above. Every propagator
;; runs once at startup so the store reaches its first fixpoint.

(initial-queue [prop-y-min-3 prop-x-eq-y])

;; ## propagate-fixpoint
;;
;; The loop is a four-step cycle.
;;
;; 1. **Dequeue** the cheapest waiting propagator.
;; 2. **Run** its `:propagate-fn` against the current store. If it
;;    returns `::failed`, abort the whole loop with `::failed`; that
;;    is a contradiction.
;; 3. **Diff** the old and new stores using `compute-events`,
;;    restricted to the propagator's `:vars` (the only places it
;;    could have changed anything).
;; 4. **Enqueue** every other propagator that subscribed to one of
;;    the events just observed. The `(not= pidx prop-idx)` guard
;;    prevents a propagator from rescheduling itself off its own
;;    output; only *other* propagators wake up.
;;
;; When the queue empties, no propagator has anything more to do
;; against the current store. That's the fixpoint. The store is
;; returned as-is, and search picks up from there.

(defn propagate-fixpoint
  "Run propagators to fixpoint. Returns updated store or ::domains/failed."
  [propagators store queue subscriptions]
  (loop [store store
         queue queue]
    (if (empty? queue)
      store
      (let [entry (first queue)
            queue (disj queue entry)
            [_ prop-idx] entry
            prop (nth propagators prop-idx)
            old-store store
            result ((:propagate-fn prop) store)]
        (if (= result ::domains/failed)
          ::domains/failed
          (let [events (compute-events old-store result (:vars prop))
                affected (for [[decision evt-set] events
                              evt evt-set
                              pidx (get-in subscriptions [decision evt] #{})
                              :when (not= pidx prop-idx)]
                          [(:priority (nth propagators pidx)) pidx])
                queue (into queue affected)]
            (recur result queue)))))))

;; The full run from scratch. Both x and y start at `[0..9]`, and the
;; two propagators converge.

(def initial-store
  {:x (domains/->IntervalDomain 0 9)
   :y (domains/->IntervalDomain 0 9)})

(def example-propagators
  [prop-y-min-3 prop-x-eq-y])

(def example-subs
  (build-subscriptions example-propagators))

(propagate-fixpoint example-propagators
                    initial-store
                    (initial-queue example-propagators)
                    example-subs)

;; What happened, step by step:
;;
;; 1. Queue starts as `#{[1 0] [1 1]}`. Dequeue `[1 0]`. `prop-y-min-3`
;;    runs and narrows y to `[3..9]`. The diff against the pre-store
;;    fires `:bounds` on `:y`. Subscribers to `:y :bounds` are `#{0
;;    1}`; the self-guard drops 0; `[1 1]` is enqueued (already
;;    present, the sorted-set absorbs the duplicate).
;; 2. Dequeue `[1 1]`. `prop-x-eq-y` runs and intersects x:[0..9] with
;;    y:[3..9], giving [3..9] for both. The diff fires `:bounds` on
;;    `:x`. Subscribers to `:x :bounds` are `#{1}`; the self-guard
;;    drops 1; no new propagator to enqueue. (`:y` didn't fire: the
;;    propagator wrote the same `[3..9]` it already had, so
;;    `compute-events` saw no change.)
;; 3. Queue empty. Return the store. Fixpoint.
;;
;; The same loop handles failure by short-circuiting. Any propagator
;; that returns `::failed` aborts the whole call. Search (next file)
;; uses that to detect dead branches.
