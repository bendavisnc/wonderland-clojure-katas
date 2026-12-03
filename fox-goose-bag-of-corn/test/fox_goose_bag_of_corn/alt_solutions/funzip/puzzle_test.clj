(ns fox-goose-bag-of-corn.alt-solutions.funzip.puzzle-test
  (:require [clojure.pprint :as pprint]
            [clojure.set]
            [clojure.test :refer :all]
            [funzip.core :as zipper]
            [funzip.zipper :as funzip-zipper]
            [fox-goose-bag-of-corn.alt-solutions.funzip.puzzle :as core]
            [fox-goose-bag-of-corn.specs]
            [orchestra.spec.test :as spec-test]))

(spec-test/instrument)

(deftest step-zero-test
  (let [step-zero (first (mapv (partial mapv set) core/start-pos))
        z         (funzip-zipper/node->zipper {:node-val step-zero})]
    (is (= {:node-val [#{:you :fox :goose :corn} #{:boat} #{}]}
           (zipper/commit z)))))

(deftest step-one-test
  (let [z  (funzip-zipper/node->zipper {:node-val [#{:you :fox :goose :corn}
                                                   #{:boat} #{}]})
        z' (core/build-up-tree z)]
    (is (= {:node-val [#{:you :fox :goose :corn} #{:boat} #{}],
            :children [{:node-val [#{:fox :corn} #{:you :boat :goose} #{}]}]}
           (zipper/commit z')))))

(deftest step-two-test
  (let [z  (funzip-zipper/node->zipper
            {:node-val [#{:you :fox :goose :corn} #{:boat} #{}],
             :children [{:node-val [#{:fox :corn} #{:you :boat :goose} #{}]}]})
        z' (core/build-up-tree z)]
    ;; (pprint/pprint (zipper/commit z'))
    (is (= {:node-val [#{:you :fox :goose :corn} #{:boat} #{}],
            :children [{:node-val [#{:fox :corn} #{:you :boat :goose} #{}],
                        :children [{:node-val [#{:fox :corn} #{:boat}
                                               #{:you :goose}]}
                                   {:node-val [#{:fox :corn} #{:boat :goose}
                                               #{:you}]}]}]}
           (zipper/commit z')))))



