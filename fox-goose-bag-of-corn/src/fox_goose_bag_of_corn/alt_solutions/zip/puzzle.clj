(ns fox-goose-bag-of-corn.alt-solutions.zip.puzzle
  "Builds up a search tree with clojure.zip
   Each iteration adds a new layer of leaves and checks if any contain the goal last step.
   Achieves breadth search behavior by first adding a closure (function) that is to be invoked to retrieve new step values."
  (:require [clojure.pprint :as pprint]
            [clojure.zip :as zipper]
            [fox-goose-bag-of-corn.logic :as logic]
            [fox-goose-bag-of-corn.steps :as steps]))

(def start-pos [[[:fox :goose :corn :you] [:boat] []]])

(defn leaf? [z] (not (zipper/down z)))

(defn leaves
  [z]
  (loop [acc []
         z'  z]
    (cond (zipper/end? z') acc
          (leaf? z')       (recur (conj acc z') (zipper/next z'))
          :else            (recur acc (zipper/next z')))))

(defn leaf->prev-steps
  [z]
  (loop [acc ()
         z'  z]
    (if (nil? (zipper/up z'))
      (into [] (conj acc (:node-val (zipper/node z'))))
      (recur (conj acc (:node-val (zipper/node z'))) (zipper/up z')))))

(defn found-result
  [z]
  (->> (leaves z)
       (filter (comp logic/result-found? :node-val zipper/node))
       (map #(leaf->prev-steps %))
       first))

(defn add-leaves
  [z next-steps]
  (if (empty? next-steps)
    z
    (add-leaves (zipper/insert-child z {:node-val (first next-steps)})
                (rest next-steps))))

(defn closure-leaf
  [z]
  {:node-val
   #(add-leaves z (steps/every-possible-next-step (leaf->prev-steps z)))})


(defn mapzipper
  [m]
  (zipper/zipper (fn [b] (map? b))
                 (fn [n] (:children n))
                 (fn [n c] (assoc n :children c))
                 m))

(defn expand-tree-phase1
  [z]
  (loop [z' z]
    (cond (zipper/end? z') (mapzipper (zipper/root z'))
          (leaf? z')       (recur (-> z'
                                      (zipper/replace (closure-leaf z'))
                                      zipper/next))
          :else            (recur (zipper/next z')))))

(defn expand-tree-phase2
  [z]
  (loop [z' z]
    (cond (zipper/end? z')                   (mapzipper (zipper/root z'))
          (fn? (:node-val (zipper/node z'))) (recur (zipper/replace
                                                     z'
                                                     (zipper/node (.invoke
                                                                   (:node-val
                                                                    (zipper/node
                                                                     z'))))))
          :else                              (recur (zipper/next z')))))

(defn build-up-tree [z] (expand-tree-phase2 (expand-tree-phase1 z)))

(defn river-crossing-plan
  []
  (loop [z (mapzipper {:node-val (first (mapv (partial mapv set) start-pos))})]
    (if-let [found-result' (found-result z)]
      found-result'
      (recur (build-up-tree z)))))

(defn -main [& _] (time (pprint/pprint (river-crossing-plan))))
