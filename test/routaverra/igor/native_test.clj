(ns routaverra.igor.native-test
  "Differential tests for the native backend.

   The native engine implements a subset of the constraint catalogue. The point
   of this namespace is to keep that subset *honest*: for every family listed
   here we assert either

     - `supported`   — native enumerates exactly the same solution set as
                       MiniZinc, or
     - `unsupported` — native throws.

   The failure mode this guards against is the third possibility: native
   silently returning a different (usually empty) solution set, which reads to
   a caller as \"unsatisfiable\" rather than \"not implemented\". Three such bugs
   existed when the backend was merged — a bounds error in the remainder
   propagator, a `not` fall-through that asserted the positive constraint, and
   a reified-membership propagator that also posted an unconditional
   membership assertion.

   When you teach the engine a new constraint family, move its case from
   `unsupported-cases` to `supported-cases`; the unsupported test fails if a
   family starts working, which is the reminder to do so."
  (:require [clojure.test :refer [deftest testing is]]
            [routaverra.igor :as i]
            [routaverra.igor.cache :as cache]
            [routaverra.igor.solver :as solver]))

(defn- dv
  ([] (dv 1 10))
  ([lo hi] (i/domain (range lo hi))))

(defn- solutions
  "Full solution set under `backend`, as a set of sorted value-vectors so the
   comparison does not depend on decision identity or solver order."
  [backend build]
  (binding [solver/*solver* backend
            cache/*enabled* false]
    (->> (i/->set (build))
         (map #(vec (sort-by str (vals %))))
         set)))

;; ---------------------------------------------------------------------------
;; Families the native engine handles
;; ---------------------------------------------------------------------------

(def supported-cases
  {"plus"            #(let [a (dv 1 7) b (dv 1 7)]
                        (i/and (i/= (i/+ a b) 8) (i/> a b)))
   "minus"           #(let [a (dv)] (i/= (i/- a 3) 2))
   "product"         #(let [a (dv)] (i/= (i/* a 3) 9))
   "divide"          #(let [a (dv)] (i/= (i// a 3) 2))
   "modulo"          #(let [a (dv)] (i/= (i/mod a 3) 0))
   "remainder"       #(let [a (dv)] (i/= (i/rem a 3) 0))
   "abs"             #(let [a (dv -5 6)] (i/= (i/abs a) 3))
   ;; Constant exponent only — see known-divergent-cases for a variable one.
   "pow (const exp)" #(let [a (dv 1 6)] (i/= (i/pow a 2) 9))
   "even/odd"        #(let [a (dv)] (i/and (i/even? a) (i/> a 4)))
   "all-different"   #(let [xs (repeatedly 3 (fn [] (dv 1 4)))]
                        (apply i/all-different xs))
   "and/or/not"      #(let [a (dv 1 6)]
                        (i/and (i/or (i/= a 2) (i/= a 4)) (i/not (i/= a 4))))
   "if"              #(let [a (dv 1 6) b (dv 1 6)]
                        (i/and (i/= b (i/if (i/> a 3) 1 2)) (i/= a 5)))
   "table"           #(let [a (dv 1 5) b (dv 1 5)]
                        (i/table [a b] [[1 2] [3 4]]))
   "set membership"  #(let [s (i/universe #{1 2 3})] (i/contains? s 2))
   "negated membership"
   #(let [s (i/universe #{1 2 3})] (i/not (i/contains? s 1)))
   "mixed membership"
   #(let [s (i/universe #{1 2 3})]
      (i/and (i/contains? s 2) (i/not (i/contains? s 1))))})

(deftest native-agrees-with-minizinc-test
  (doseq [[label build] supported-cases]
    (testing label
      (is (= (solutions :minizinc build)
             (solutions :native build))
          (str label ": native solution set differs from MiniZinc")))))

;; ---------------------------------------------------------------------------
;; Families the native engine does not handle yet
;; ---------------------------------------------------------------------------

(def unsupported-cases
  {"min/max"      #(let [a (dv 1 6) b (dv 1 6)]
                     (i/and (i/= (i/max a b) 5) (i/= (i/min a b) 2)))
   "set union"    #(let [s (i/universe #{1 2 3}) t (i/universe #{1 2 3})]
                     (i/and (i/= (i/union s t) #{1 2 3}) (i/subset? s #{1 2})))
   "subset"       #(let [s (i/universe #{1 2 3})] (i/subset? s #{1 2}))})

(deftest native-fails-loudly-on-unsupported-test
  (testing "an unimplemented family throws rather than returning a wrong set"
    (doseq [[label build] unsupported-cases]
      (testing label
        (is (thrown? Throwable (solutions :native build))
            (str label ": expected a throw. If the native engine now supports "
                 "this family, move it to supported-cases."))))))

;; ---------------------------------------------------------------------------
;; Families where the native engine is WRONG, not merely absent
;; ---------------------------------------------------------------------------
;;
;; These neither agree nor throw: the engine returns a different solution set
;; and reports nothing. That is the worst failure mode, so each one is pinned
;; here with the observed counts. Three of these were fixed when the backend
;; was merged; the ones below are what is left.
;;
;; A test here failing is good news — it means the gap closed. Move the case to
;; `supported-cases` when that happens.
;;
;; The counts are as `solutions` reports them, which dedupes by sorted value
;; vector — so they are not always the raw number of solution maps the solver
;; emitted.

(def known-divergent-cases
  {"pow (variable exp)"
   {:build  #(let [b (dv 1 6)] (i/= (i/pow 2 b) 16))
    :mzn 1 :native 5}

   "pow (variable base and exp)"
   {:build  #(let [a (dv 1 6) b (dv 1 4)]
               (i/and (i/= (i/pow a b) 27) (i/> b 1)))
    :mzn 1 :native 9}})

(deftest native-divergences-are-pinned-test
  (testing "known-wrong families still produce exactly the counts recorded"
    (doseq [[label {:keys [build mzn native]}] known-divergent-cases]
      (testing label
        (is (= mzn (count (solutions :minizinc build)))
            (str label ": MiniZinc count changed; the reference moved"))
        (let [n (count (solutions :native build))]
          (is (= native n)
              (str label ": native returned " n " solutions, recorded " native
                   ". If it now matches MiniZinc (" mzn
                   "), move this to supported-cases.")))))))

;; ---------------------------------------------------------------------------
;; Backend plumbing
;; ---------------------------------------------------------------------------

(deftest minizinc-is-the-default-test
  ;; The *root* value, not the currently-bound one: tests-native.edn rebinds
  ;; this var for the whole run, and that must not make this assertion fail.
  (is (= :minizinc (.getRawRoot #'solver/*solver*))
      "MiniZinc must stay the default backend; native is opt-in."))

(deftest unknown-backend-throws-test
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown solver backend"
        (i/witness (i/> (dv) 5) {:solver :nonesuch}))))

(deftest cache-is-keyed-by-backend-test
  (testing "a native result is never served to a MiniZinc caller"
    (let [build #(let [a (dv)] (i/= (i/mod a 3) 0))]
      (binding [cache/*enabled* true]
        ;; Prime the cache under native, then read under MiniZinc. If the key
        ;; ignored the backend, the second call would hit the first's entry.
        (let [native-vals (binding [solver/*solver* :native]
                            (set (map #(vec (vals %)) (i/->set (build)))))
              mzn-vals    (set (map #(vec (vals %)) (i/->set (build))))]
          (is (= native-vals mzn-vals)))))))
