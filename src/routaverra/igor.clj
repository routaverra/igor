(ns routaverra.igor
  (:refer-clojure :exclude [+ - * / = > < >= <= and or not if cond some every?
                             mod rem inc dec even? odd? pos? neg? zero?
                             true? false? not= contains? count max min nth abs
                             resolve])
  (:require [routaverra.igor.api :as api]
            [routaverra.igor.protocols :as protocols]
            [routaverra.igor.solver :as solver]
            [routaverra.igor.terms.core :as terms]
            [routaverra.igor.terms.set :as terms.set]
            [routaverra.igor.terms.introduced :as terms.introduced]
            [routaverra.igor.graph :as graph]
            [routaverra.igor.extensional :as extensional]
            [routaverra.igor.alternatives :as alternatives]
            [routaverra.igor.cache :as cache]
            [clojure.core.async :as async]
            [clojure.walk :as walk]))

;; --- Backend selection ---
;;
;; Two backends solve the same models: :minizinc (default) compiles to
;; MiniZinc and shells out; :native runs the pure-Clojure propagator engine.
;; The native backend is incomplete — it covers a subset of the constraint
;; catalogue — so MiniZinc remains the default. Select per call with
;; {:solver :native}, or for a whole block by rebinding *solver*.

;; The canonical dynamic var lives in routaverra.igor.solver — solver.clj
;; cannot require this namespace, so there is deliberately no second copy of
;; it here. Rebind it through `with-solver` (or name it directly as
;; routaverra.igor.solver/*solver*); a `def` here would look bindable while
;; having no effect on dispatch.

(defmacro with-solver
  "Evaluates body with `backend` (:minizinc or :native) as the active solver.

     (i/with-solver :native
       (i/witness my-constraint))"
  [backend & body]
  `(binding [solver/*solver* ~backend]
     ~@body))

(def fresh api/fresh)
(def domain api/domain)
(def universe api/universe)
(def bool api/bool)
(def bind api/bind)

;; --- Solving ---
;;
;; A constraint model is an intensional description of a set. `witness`,
;; `maximize`, and `minimize` return a single element (blocking); `->seq`,
;; `->set`, and `->chan` coerce the whole set into a Clojure collection.
;; `core.async` is confined to `->chan`.

(defn witness
  "Returns a single witness — one element of the set the constraint describes —
   as a map of {Decision -> value}, or nil when the set is empty
   (unsatisfiable). Blocking."
  ([term]
   (witness term {}))
  ([term opts]
   (solver/witness opts term nil)))

(defn ->seq
  "Returns a lazy seq of every element of the set the constraint describes, in
   solver order. Each element is a solution map of {Decision -> value}.

   With {:maximize obj} or {:minimize obj} in opts, streams the solver's
   improving best-so-far trajectory for that objective; the last element is the
   optimum (`maximize`/`minimize` are the intended spelling for just the optimum)."
  ([term]
   (->seq term {}))
  ([term opts]
   (let [objective (clojure.core/or (:maximize opts) (:minimize opts))
         direction (clojure.core/cond
                     (:maximize opts) :maximize
                     (:minimize opts) :minimize
                     :else            nil)]
     (solver/solution-seq (cond-> (assoc opts :all? true)
                            direction (assoc :direction direction))
                          term objective))))

(defn ->set
  "Returns the extension of the set the constraint describes: a realized
   hash-set of every solution, each a map of {Decision -> value}."
  ([term]
   (->set term {}))
  ([term opts]
   (set (->seq term opts))))

(defn ->chan
  "Returns a core.async channel that streams every element of the set the
   constraint describes, then closes. A solver error is delivered on the channel
   as a {:routaverra.igor.adapter/error <message>} value. The only execution
   surface that touches core.async."
  ([term]
   (->chan term {}))
  ([term opts]
   (let [ch (async/chan)]
     (async/thread
       (try
         (doseq [sol (->seq term opts)]
           (async/>!! ch sol))
         (catch Throwable t
           (async/>!! ch {:routaverra.igor.adapter/error (.getMessage t)})))
       (async/close! ch))
     ch)))

(defn resolve
  "Walks form, replacing decision variables with solved values and evaluating
   igor term expressions to concrete results.
   The 'second half' of solve — useful when you already have a solution."
  [solution form]
  (walk/postwalk
    (fn [x]
      (clojure.core/cond
        (api/decision? x) (get solution x x)
        (satisfies? protocols/IExpress x) (protocols/evaluate x solution)
        :else x))
    form))

(defn solve
  "Satisfies the constraint and walks form, replacing every decision
   variable with its solved value. Returns nil when unsatisfiable."
  [constraint form]
  (when-let [solution (witness constraint)]
    (resolve solution form)))

(defn maximize
  "Returns the element of the set that maximizes the objective expression, as a
   solution map, or nil when the set is empty. A blocking sibling of `witness`."
  ([obj constraint]
   (maximize obj constraint {}))
  ([obj constraint opts]
   (last (solver/solution-seq (assoc opts :all? false :direction :maximize) constraint obj))))

(defn minimize
  "Returns the element of the set that minimizes the objective expression, as a
   solution map, or nil when the set is empty. A blocking sibling of `witness`."
  ([obj constraint]
   (minimize obj constraint {}))
  ([obj constraint opts]
   (last (solver/solution-seq (assoc opts :all? false :direction :minimize) constraint obj))))

(def decision? api/decision?)

(defn unresolved? [x]
  (boolean (api/cacheing-decisions x)))

;; --- Re-exported term constructors ---

(def + terms/plus)
(def * terms/product)
(def - terms/minus)
(def / terms/divide)
(def inc terms/inc*)
(def dec terms/dec*)
(def = terms/equals)
(def not= terms/not-equals)
(def > terms/greater-than)
(def < terms/less-than)
(def >= terms/gte)
(def <= terms/lte)
(def and terms/and*)
(def or terms/or*)
(def not terms/not*)
(def ?> terms.introduced/?>*)
(def <? terms.introduced/<?*)
(def <?> terms.introduced/<?>*)
(def if terms/iff)
(def cond terms/cond*)
(def even? terms/even?*)
(def odd? terms/odd?*)
(def pos? terms/pos?*)
(def neg? terms/neg?*)
(def zero? terms/zero?*)
(def true? terms/true?*)
(def false? terms/false?*)
(def mod terms/modulo)
(def rem terms/remainder)
(def max terms/max*)
(def min terms/min*)
(def count terms/count*)
(def nth terms/nth*)
(def abs terms/abs*)
(def pow terms/pow*)
(def all-different terms/all-different)
(def contains? terms/contains?*)
(def intersection terms.set/intersection)
(def difference terms.set/difference)
(def sym-diff terms.set/sym-diff)
(def union terms.set/union)
(def subset? terms.set/subset?)
(def superset? terms.set/superset?)
(def set< terms.set/set<)
(def set<= terms.set/set<=)
(def every? terms/every?*)
(def some terms/some*)
(def image terms.introduced/image)
(def digraph graph/digraph)
(def active-nodes graph/active-nodes)
(def active-edges graph/active-edges)
(def circuit graph/circuit)
(def subcircuit graph/subcircuit)
(def subgraph graph/subgraph)
(def path graph/path)
(def dpath graph/dpath)
(def bounded-path graph/bounded-path)
(def bounded-dpath graph/bounded-dpath)
(def reachable graph/reachable)
(def dreachable graph/dreachable)
(def connected graph/connected)
(def dconnected graph/dconnected)
(def dag graph/dag)
(def tree graph/tree)
(def dtree graph/dtree)
(def weighted-spanning-tree graph/weighted-spanning-tree)
(def d-weighted-spanning-tree graph/d-weighted-spanning-tree)
(def table extensional/table)
(def regular extensional/regular)
(def cost-regular extensional/cost-regular)

(defn validate-solution
  "Evaluate a constraint against a solution map in pure Clojure.
   Returns true if the solution satisfies the constraint, false otherwise."
  [constraint solution]
  (protocols/evaluate constraint solution))

;; --- Cache ---

(def clear-cache! cache/clear!)

;; --- Constructive disjunction ---

(def alternatives alternatives/alternatives)
(def choice alternatives/choice)
