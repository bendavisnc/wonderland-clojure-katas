(ns fox-goose-bag-of-corn.alt-solutions.funzip.puzzle
  "Builds up a search tree with clojure.zip
   Each iteration adds a new layer of leaves and checks if any contain the goal last step.
   Achieves breadth search behavior by first adding a closure (function) that is to be invoked to retrieve new step values."
  (:require [clojure.pprint :as pprint]
            [fox-goose-bag-of-corn.logic :as logic]
            [fox-goose-bag-of-corn.steps :as steps]
            [funzip.core :as funzip]
            [funzip.move-result :as move-result]
            [funzip.protocols :refer [CanBeZipper]]
            [funzip.zipper :as zipper]))

(def start-pos [[[:fox :goose :corn :you] [:boat] []]])

(extend-type clojure.lang.IPersistentMap
 CanBeZipper
   (unzip [this] (:children this))
   (zip [this children] (assoc this :children children)))


(defn leaf? [z] (move-result/fail? (funzip/try-move-down-left z)))

(defn leaves
  [z]
  (loop [acc []
         z*  (funzip/stay z)]
    (cond (move-result/fail? z*)       acc
          (leaf? (move-result/get z*)) (recur
                                        (conj acc (move-result/get z*))
                                        (funzip/try-advance-preorder-depth-first
                                         (move-result/get z*)))
          :else                        (recur
                                        acc
                                        (funzip/try-advance-preorder-depth-first
                                         (move-result/get z*))))))

(defn leaf->prev-steps
  [z]
  (loop [acc ()
         z'  z]
    (if (zipper/top? z')
      (into [] (conj acc (:node-val (:focus z'))))
      (recur (conj acc (:node-val (:focus z'))) (funzip/move-up z')))))

(defn found-result
  [z]
  (->> (leaves z)
       (filter (comp logic/result-found? :node-val :focus))
       (map #(leaf->prev-steps %))
       first))

(defn add-leaves
  [z next-steps]
  (if (empty? next-steps)
    z
    (add-leaves (funzip/move-up
                 (funzip/insert-down-left z {:node-val (first next-steps)}))
                (rest next-steps))))

(defn closure-leaf
  [n]
  {:node-val
   #(add-leaves n (steps/every-possible-next-step (leaf->prev-steps n)))})

(defn expand-tree-phase1
  [z]
  (loop [z* (funzip/stay z)]
    (cond (move-result/fail? z*) (funzip/move-to-top (:origin z*))
          (leaf? (move-result/get z*))
          (recur (-> z*
                     move-result/get
                     (funzip/set (closure-leaf (move-result/get z*)))
                     funzip/try-advance-preorder-depth-first))
          :else (recur (funzip/try-advance-preorder-depth-first (move-result/get
                                                                 z*))))))

(defn expand-tree-phase2
  [z]
  (loop [z* (funzip/stay z)]
    (cond (move-result/fail? z*) (funzip/move-to-top (:origin z*))
          (fn? (:node-val (:focus (move-result/get z*))))
          (let [closure-node (:focus (.invoke (:node-val
                                               (:focus (move-result/get z*)))))
                z'           (move-result/get z*)
                z''          (funzip/set z' closure-node)]
            (recur (funzip/stay z'')))
          :else (recur (funzip/try-advance-preorder-depth-first (move-result/get
                                                                 z*))))))

(defn build-up-tree [z] (expand-tree-phase2 (expand-tree-phase1 z)))

(defn river-crossing-plan
  []
  (loop [z (zipper/node->zipper {:node-val (first (mapv (partial mapv set)
                                                        start-pos))})]
    (if-let [found-result' (found-result z)]
      found-result'
      (recur (build-up-tree z)))))

(defn -main [& _] (time (pprint/pprint (river-crossing-plan))))
