(ns fox-goose-bag-of-corn.specs
  (:require [fox-goose-bag-of-corn.steps :as fgbc-steps]
            [fox-goose-bag-of-corn.puzzle :as puzzle]
            [fox-goose-bag-of-corn.logic :as logic]
            [clojure.spec.alpha :as spec])
  (:import [clojure.lang IPersistentVector PersistentQueue]))

(spec/def ::step-values #{:fox :goose :corn :you :boat})

(spec/def ::step-partition (spec/coll-of ::step-values))

(spec/def ::step (spec/coll-of ::step-partition :count 3 :kind vector?))

(spec/def ::steps (spec/coll-of ::step))

(spec/def ::steps-queue
  (spec/every ::steps :kind (partial instance? PersistentQueue)))

(spec/fdef fbgc-steps/every-possible-next-step
 :args
 (spec/cat :steps
           ::steps))

(spec/fdef logic/result-found?
 :args
 (spec/cat :step
           ::step))

(spec/fdef logic/find-where-are-you?
 :args
 (spec/cat :steps
           ::steps))

(spec/fdef logic/everyones-safe?
 :args
 (spec/cat :step
           ::step))
