(ns routaverra.igor.solver
  (:require [routaverra.igor.api :as api]
            [routaverra.igor.flattener :as flattener]
            [routaverra.igor.protocols :as protocols]
            [routaverra.igor.types :as types]
            [routaverra.igor.cache :as cache]
            [clojure.string :as string]
            [clojure.spec.alpha :as spec]
            [routaverra.igor.adapter :as adapter]
            [routaverra.igor.utils.string :refer [>>]]
            [routaverra.igor.native.engine :as native]))

(def ^:dynamic *solver*
  "Which backend solves. :minizinc (default) compiles to MiniZinc and shells
   out; :native runs the pure-Clojure propagator engine in
   routaverra.igor.native. Overridable per call via the :solver opt."
  :minizinc)

(def ^:dynamic *debug* false)
(def ^:dynamic *validate?* false)

(defn ->output [decisions]
  (let [var-string (->> (for [decision (sort-by :id (-> decisions keys))]
                          (>> {:x (protocols/translate decision)}
                              "\\\"\\({{x}})\\\""))
                        (interpose " ")
                        (apply str))]
    (>> {:x var-string}
        "output([\"[{{x}}]\"]);")))

(defn collect-keywords
  "Collect all keyword values from decision bindings and constraint argv vectors.
   Only collects keywords that participate as domain values, not structural record keys."
  [constraint decisions bindings]
  (let [;; Keywords from decision binding ranges (e.g. domain/universe over keywords)
        from-bindings (->> decisions
                           keys
                           (keep #(api/binding-set (get bindings %)))
                           (mapcat identity)
                           (filter keyword?)
                           set)
        ;; Keywords used as literal values in constraint expressions
        from-tree (reduce (fn [acc n]
                            (cond
                              (and (satisfies? protocols/IExpress n)
                                   (instance? clojure.lang.IRecord n)
                                   (:argv n))
                              (into acc (filter keyword? (:argv n)))

                              (set? n)
                              (into acc (filter keyword? n))

                              :else acc))
                          #{}
                          (tree-seq coll? seq constraint))]
    (into from-bindings from-tree)))

(defn keyword-enum-declaration
  "Generate MiniZinc enum declaration for all keywords in the problem."
  [keywords]
  (when (seq keywords)
    (let [sorted-kws (sort keywords)
          mzn-names (map api/keyword->mzn-name sorted-kws)]
      (str "enum Keyword = {" (string/join ", " mzn-names) "};"))))

(defn keyword-reverse-lookup
  "Build a map from MiniZinc enum name string to Clojure keyword."
  [keywords]
  (into {} (map (fn [kw] [(api/keyword->mzn-name kw) kw]) keywords)))

(defn decisions->var-declarations [decisions bindings]
  (->> decisions
       (map (fn [[decision domain]]
              (let [set (api/binding-set (get bindings decision))
                    type (types/domain->type domain)
                    env {:range (some-> set protocols/translate)
                         :decision (protocols/translate decision)}
                    >>* (partial >> env)]
                (cond
                  (= type types/Set)
                  (if set
                    (>>* "var set of {{range}}: {{decision}};")
                    (throw (ex-info (str "unbound set decision: " (protocols/write decision)) {})))

                  (= type types/Numeric)
                  (if set
                    (>>* "var {{range}}: {{decision}};")
                    (if (or (api/impl-decision? decision)
                            (api/lexical-decision? decision))
                      (>>* "var int: {{decision}};")
                      (throw (ex-info
                              (str "unbound numeric decision: " (protocols/write decision)
                                   ". Use (i/bind coll decision) or (i/domain coll) to specify bounds.")
                              {}))))

                  (= type types/Bool)
                  (>>* "var bool: {{decision}};")

                  (= type types/Keyword)
                  (if set
                    (>>* "var {{range}}: {{decision}};")
                    (>>* "var Keyword: {{decision}};"))))))
       sort))

(def ^:dynamic *keyword-lookup* nil)

(defmulti detranspile*
  (fn [decisions [decision _out-str]]
    (types/domain->type (get decisions decision))))

(defmethod detranspile* types/Numeric [_ [_ out-str]]
  (Integer/parseInt out-str))

(defmethod detranspile* types/Bool [_ [_ out-str]]
  (Boolean/parseBoolean out-str))

(defmethod detranspile* types/Set [_ [_ out-str]]
  (if (re-matches #"[0-9]*\.\.[0-9]*" out-str)
    (let [[lower upper] (->> (string/split out-str #"\.\.")
                             (map #(Integer/parseInt %)))]
      (apply sorted-set (range lower (+ 1 upper))))
    ;; Set could contain enum values — check and convert
    (let [elements (-> out-str
                       (string/replace #"[{}]" "")
                       string/trim)]
      (if (string/blank? elements)
        (sorted-set)
        (let [parts (map string/trim (string/split elements #","))]
          (if (every? #(re-matches #"-?[0-9]+" %) parts)
            (apply sorted-set (map #(Integer/parseInt %) parts))
            ;; enum values — look up keywords
            (into #{} (map #(get *keyword-lookup* %) parts))))))))

(defmethod detranspile* types/Keyword [_ [_ out-str]]
  (get *keyword-lookup* out-str))

(defn detranspile-full
  "Parse MiniZinc output into a full solution map including impl decisions."
  [decisions out-str]
  (->> (string/split out-str #"\n")
       first
       read-string
       (interleave (sort-by :id (-> decisions keys)))
       (partition 2)
       (map (partial detranspile* decisions))
       (zipmap (sort-by :id (-> decisions keys)))))

(defn filter-impl-decisions
  "Remove impl decisions from a solution map."
  [solution]
  (into {} (filter (comp (complement api/impl-decision?) key) solution)))

(defn detranspile [& [decisions out-str :as args]]
  (filter-impl-decisions (detranspile-full decisions out-str)))

(defn expand-all [node]
  (clojure.walk/prewalk
   (fn [n]
     (if
      (satisfies? protocols/IExpand n)
       (protocols/expand n)
       n))
   node))

(defn collect-includes [node]
  (reduce (fn [acc n]
            (if (satisfies? protocols/IInclude n)
              (into acc (protocols/mzn-includes n))
              acc))
          #{}
          (tree-seq coll? seq node)))

(def ^:dynamic *flatten?* true)

(defn prepare-model
  "Shared front-end for every backend: force decision types, expand terms,
   conjunctively flatten, and merge decisions/bindings.

   Returns {:constraints :merged-decisions :merged-bindings :objective-var
            :direction :all-keywords :expanded-constraint}. Backends consume
   this instead of re-deriving it, so MiniZinc and the native engine always
   see the same flattened model."
  [opts constraint objective]
  (let [model-decisions (api/merge-with-key
                         api/intersect-domains
                         (api/cacheing-decisions constraint)
                         (when objective (api/cacheing-decisions objective)))
        constraint-with-forced-decisions-and-expanded-terms
        (clojure.walk/postwalk
         (fn [x]
           (cond
             (and (api/decision? x)
                  (not (api/lexical-decision? x)))
             (api/force-type x (types/domain->type (get model-decisions x)))

             (satisfies? protocols/IExpand x)
             (expand-all x)

             :else x))
         constraint)
        [obj & obj-consts] (when objective
                             (if *flatten?*
                               (flattener/conjuctive-flattening objective)
                               [objective]))
        constraints (if *flatten?*
                      (concat (flattener/conjuctive-flattening
                               constraint-with-forced-decisions-and-expanded-terms)
                              obj-consts)
                      [constraint-with-forced-decisions-and-expanded-terms])
        merged-decisions (apply
                          api/merge-with-key
                          api/intersect-domains
                          model-decisions
                          (map api/cacheing-decisions constraints))
        merged-bindings (apply
                         api/merge-with-key
                         (partial api/intersect-bindings "ignore")
                         (concat (map protocols/bindings constraints)
                                 (when objective [(protocols/bindings objective)])))
        all-keywords (collect-keywords constraint merged-decisions merged-bindings)]
    {:constraints          constraints
     :merged-decisions     merged-decisions
     :merged-bindings      merged-bindings
     :objective-var        obj
     :direction            (or (:direction opts) (when objective :maximize))
     :all-keywords         all-keywords
     :expanded-constraint  constraint-with-forced-decisions-and-expanded-terms}))

(defn- solve-mzn
  "Generate MiniZinc and invoke the solver. In *debug* mode returns the generated
   model string; otherwise returns the adapter's lazy solution source:
     {:solutions <lazy seq of solution maps> :complete? <promise> :error <promise>}"
  [{:keys [all?] :as opts} constraint objective]
  (let [{:keys [constraints merged-decisions merged-bindings
                objective-var direction all-keywords expanded-constraint]}
        (prepare-model opts constraint objective)
        directive-str (if objective
                        (>> {:e (protocols/translate objective-var)
                             :d (name direction)}
                            "solve {{d}} {{e}};")
                        "solve satisfy;")
        constraint-str (->> constraints
                            (map (fn [constraint] (>> {:e (protocols/translate constraint)}
                                                      "constraint {{e}};")))
                            (interpose "\n")
                            (apply str))
        var-declarations-str (decisions->var-declarations
                              merged-decisions
                              merged-bindings)
        output-str (->output merged-decisions)
        includes (into (collect-includes expanded-constraint)
                       (when objective (collect-includes objective)))
        include-strs (mapv #(str "include \"" % "\";") (sort includes))
        enum-decl (keyword-enum-declaration all-keywords)
        kw-lookup (keyword-reverse-lookup all-keywords)
        mzn-parts (cond-> (into include-strs
                                (if enum-decl
                                  (into [enum-decl] var-declarations-str)
                                  var-declarations-str))
                    constraint-str (conj constraint-str)
                    :always (conj output-str directive-str))
        mzn (apply str (interpose "\n" mzn-parts))]
    (if *debug*
      (do (spit "scratch/mzn" mzn) mzn)
      (let [detranspile-fn (if *validate?*
                             (fn [out-str]
                               (binding [*keyword-lookup* kw-lookup]
                                 (let [full-solution (detranspile-full merged-decisions out-str)
                                       valid? (protocols/evaluate constraint full-solution)]
                                   (when-not valid?
                                     (throw (ex-info "Solution validation failed: MiniZinc solution does not satisfy the original constraint"
                                                     {:solution (filter-impl-decisions full-solution)})))
                                   (filter-impl-decisions full-solution))))
                             (fn [out-str]
                               (binding [*keyword-lookup* kw-lookup]
                                 (detranspile merged-decisions out-str))))]
        (adapter/minizinc-solution-seq (adapter/env)
                                       all? mzn detranspile-fn
                                       {:timeout-ms (:timeout-ms opts)})))))

(defn- resolve-backend
  "Pins the effective backend into opts so every downstream consumer — the cache
   key included — agrees on which solver produced a result. Without this, a
   dynamically-bound *solver* would be invisible to cache-key, which would then
   file native results under the MiniZinc key."
  [opts]
  (assoc opts :solver (get opts :solver *solver*)))

(defn- solve-native
  "Native backend: run the propagator engine and adapt its result to the same
   solution-source shape solve-mzn returns, so solution-seq/witness stay
   backend-agnostic:
     {:solutions <seq of solution maps> :complete? <promise> :error <promise>}

   The engine searches exhaustively in-process, so an :all? search that returns
   is complete by construction; a single-solution search is not."
  [{:keys [all?] :as opts} constraint objective]
  (let [model     (prepare-model opts constraint objective)
        result    (native/solve-native-sync opts model)
        solutions (cond
                    (nil? result) []
                    all?          (vec result)
                    :else         [result])]
    {:solutions solutions
     :complete? (doto (promise) (deliver (boolean all?)))
     :error     (doto (promise) (deliver nil))}))

(defn- solution-source
  "Dispatch to the configured backend, returning a solution source map.
   `*debug*` is MiniZinc-specific (it dumps generated .mzn) and is handled by
   callers before they reach here."
  [opts constraint objective]
  (let [backend (:solver opts)]
    (case backend
      :minizinc (solve-mzn opts constraint objective)
      :native   (solve-native opts constraint objective)
      (throw (ex-info (str "unknown solver backend: " backend)
                      {:solver backend :supported #{:minizinc :native}})))))

(defn- check-model [constraint objective direction]
  (assert (some? constraint))
  (assert (contains? (protocols/codomain constraint) types/Bool))
  (assert (or (nil? objective) (contains? (protocols/codomain objective) types/Numeric)))
  (assert (or (nil? direction) (#{:maximize :minimize} direction))))

(defn- cache-lookup
  "Read the cache for this model. Returns {:decisions ds :cached-vals #{...}|nil
   :complete? bool}. :decisions is nil in *debug* mode (cache bypassed)."
  [opts constraint objective]
  (let [decisions (when-not *debug* (cache/decisions-for constraint objective))
        cached    (when decisions (cache/lookup-solutions constraint objective opts))]
    {:decisions   decisions
     :cached-vals (:solutions cached)
     :complete?   (:complete? cached)}))

(defn solution-seq
  "Cache-aware lazy seq of solution maps for constraint (+ optional objective).

   Emits any cached solutions first, then fresh, deduped solver solutions. On
   natural end-of-stream (full realization) it writes the merged solution set to
   the cache with the solver's completeness flag; partial realization writes
   nothing. Realizing past a solver error throws an ex-info.

   This is the single primitive under ->seq/->set/->chan and maximize/minimize."
  [{:keys [direction] :as opts} constraint objective]
  (check-model constraint objective direction)
  (let [opts (resolve-backend opts)]
   (if *debug*
    (solve-mzn opts constraint objective)
    (let [{:keys [decisions cached-vals complete?]} (cache-lookup opts constraint objective)]
      (if (and (seq cached-vals) complete?)
        ;; Complete cache: hand back the known set with no solver invocation.
        (map #(cache/values->solution decisions %) cached-vals)
        (let [{:keys [solutions error] solver-complete? :complete?}
              (solution-source opts constraint objective)
              fresh (fn fresh [ss seen]
                      (lazy-seq
                       (if (seq ss)
                         (let [sol  (first ss)
                               vals (cache/solution->values decisions sol)]
                           (if (contains? seen vals)
                             (fresh (rest ss) seen)
                             (cons sol (fresh (rest ss) (conj seen vals)))))
                         ;; End-of-stream: surface errors, then persist the set.
                         (do
                           (when-let [e (deref error)]
                             (throw (ex-info e {})))
                           (cache/add-solutions! constraint objective opts
                                                 seen (deref solver-complete?))
                           nil))))]
          (concat (map #(cache/values->solution decisions %) cached-vals)
                  (fresh solutions (set cached-vals)))))))))

(defn witness
  "First solution map for constraint (or nil when unsatisfiable). Blocking.

   Returns a cached solution when one is known; otherwise runs the solver, takes
   the first solution, and records it — leaving the cache entry incomplete, since
   only one element of the set was demanded."
  [opts constraint objective]
  (check-model constraint objective (:direction opts))
  (let [opts (resolve-backend opts)]
   (if *debug*
    (solve-mzn (assoc opts :all? false) constraint objective)
    (let [{:keys [decisions cached-vals]} (cache-lookup opts constraint objective)]
      (if (seq cached-vals)
        (cache/values->solution decisions (first cached-vals))
        (let [{:keys [solutions error]} (solution-source (assoc opts :all? false) constraint objective)]
          (if-let [sol (first solutions)]
            (do
              (cache/add-solutions! constraint objective opts
                                    #{(cache/solution->values decisions sol)} false)
              sol)
            ;; No solution: the seq is exhausted, so the error promise is set.
            (do (when-let [e (deref error)]
                  (throw (ex-info e {})))
                nil))))))))
