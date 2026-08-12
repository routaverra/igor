(ns routaverra.igor.solver-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.core.async :as async]
            [routaverra.igor :as i]))

(deftest witness-sync-test
  (testing "witness returns a single valid solution"
    (let [x (i/domain #{1 2 3})
          sol (i/witness (i/>= x 1))]
      (is (map? sol))
      (is (#{1 2 3} (get sol x))))))

(deftest elements-sync-test
  (testing "elements returns all solutions"
    (let [x (i/domain #{1 2 3})
          sols (i/elements (i/>= x 1))]
      (is (set? sols))
      (is (= 3 (clojure.core/count sols)))
      (is (= #{1 2 3} (set (map #(get % x) sols)))))))

(deftest witness-async-test
  (testing "witness async returns a channel with one solution"
    (let [x (i/domain #{1 2 3})
          ch (i/witness (i/>= x 1) {:async? true})
          sol (async/alt!! ch ([v] v)
                           (async/timeout 5000) :timeout)]
      (is (not= :timeout sol))
      (is (map? sol))
      (is (#{1 2 3} (get sol x))))))

(deftest elements-async-test
  (testing "elements async streams all solutions then closes"
    (let [x (i/domain #{1 2 3})
          ch (i/elements (i/>= x 1) {:async? true})
          sols (async/<!! (async/go-loop [acc []]
                            (let [[v _] (async/alts! [ch (async/timeout 5000)])]
                              (if v
                                (recur (conj acc v))
                                acc))))]
      (is (= 3 (clojure.core/count sols)))
      (is (= #{1 2 3} (set (map #(get % x) sols)))))))

(deftest minimize-async-test
  (testing "minimize async returns a channel with optimal solution"
    (let [x (i/domain (range 1 11))
          ch (i/minimize x (i/>= x 0) {:async? true})
          sol (async/<!! (async/go-loop [last-sol nil]
                           (let [[v _] (async/alts! [ch (async/timeout 5000)])]
                             (if v
                               (recur v)
                               last-sol))))]
      (is (map? sol))
      (is (= 1 (get sol x))))))
