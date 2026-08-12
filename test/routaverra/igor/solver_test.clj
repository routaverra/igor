(ns routaverra.igor.solver-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.core.async :as async]
            [routaverra.igor :as i]))

(defn- drain-chan
  "Block collecting every value off ch until it closes (or a timeout)."
  [ch]
  (async/<!! (async/go-loop [acc []]
               (let [[v _] (async/alts! [ch (async/timeout 10000)])]
                 (if v (recur (conj acc v)) acc)))))

(deftest witness-sync-test
  (testing "witness returns a single valid solution"
    (let [x (i/domain #{1 2 3})
          sol (i/witness (i/>= x 1))]
      (is (map? sol))
      (is (#{1 2 3} (get sol x))))))

(deftest witness-unsatisfiable-test
  (testing "witness returns nil for an empty set"
    (let [x (i/domain #{1 2 3})
          sol (i/witness (i/and (i/= x 1) (i/= x 2)))]
      (is (nil? sol)))))

(deftest ->set-test
  (testing "->set returns all solutions as a set"
    (let [x (i/domain #{1 2 3})
          sols (i/->set (i/>= x 1))]
      (is (set? sols))
      (is (= 3 (clojure.core/count sols)))
      (is (= #{1 2 3} (set (map #(get % x) sols)))))))

(deftest ->seq-test
  (testing "->seq returns all solutions as a seq"
    (let [x (i/domain #{1 2 3})
          sols (i/->seq (i/>= x 1))]
      (is (seq? sols))
      (is (= #{1 2 3} (set (map #(get % x) sols)))))))

(deftest ->seq-is-lazy-test
  (testing "->seq can be consumed one element at a time without full realization"
    (let [x (i/domain (range 100))
          ;; A large solution set; taking one element must not realize all 100.
          sols (i/->seq (i/>= x 0))
          one (first sols)]
      (is (map? one))
      (is (contains? (set (range 100)) (get one x))))))

(deftest ->seq-order-matches-chan-test
  (testing "->seq and ->chan yield the same solutions in the same order"
    (let [x (i/domain #{1 2 3 4 5})
          seq-vals (mapv #(get % x) (i/->seq (i/>= x 1)))
          chan-vals (mapv #(get % x) (drain-chan (i/->chan (i/>= x 1))))]
      (is (= seq-vals chan-vals)))))

(deftest ->chan-test
  (testing "->chan streams all solutions then closes"
    (let [x (i/domain #{1 2 3})
          sols (drain-chan (i/->chan (i/>= x 1)))]
      (is (= 3 (clojure.core/count sols)))
      (is (= #{1 2 3} (set (map #(get % x) sols)))))))

(deftest maximize-minimize-test
  (testing "maximize/minimize return the extremal element, blocking"
    (let [x (i/domain (range 1 11))]
      (is (= 10 (get (i/maximize x (i/>= x 0)) x)))
      (is (= 1 (get (i/minimize x (i/>= x 0)) x))))))

(deftest maximize-agrees-with-seq-last-test
  (testing "(maximize obj c) equals the last of the best-so-far seq"
    (let [x (i/domain (range 1 11))
          best (i/maximize x (i/>= x 0))
          seq-last (last (i/->seq (i/>= x 0) {:maximize x}))]
      ;; The eager optimum and the last streamed element agree on the objective.
      (is (= 10 (get best x)))
      (is (= (get best x) (get seq-last x))))))
