;; graph.clj
;; Graph algorithms on top of Ubergraph.

(ns graph
  (:require [ubergraph.core :as uber]))

(defn- all-paths-fn
  "Recursively find all the paths."
  [G start end state]
  (if (= start end)
    (-> state
        (update :path #(conj % end))
        (update :visited #(disj % start)))
    ;;else
    (let [state' (-> state
                     (update :visited #(conj % start))
                     (update :path #(conj % start)))]
      (for [v (uber/neighbors G start)
            :when (not (contains? (:visited state') v))]
        (all-paths-fn G v end state')))))

(defn all-paths
  "Find all paths from src to dest, subject to rules."
  [G src dest]
  (let [state {:visited #{}
               :path clojure.lang.PersistentQueue/EMPTY}]
    (->> state
         (all-paths-fn G src dest)
         flatten
         (map (comp seq :path)))))

(defn count-paths-between
  "Count all simple paths between start and end using memoized DFS."
  [g start end]
  (let [memo (atom {})]
    (letfn [(count-paths [current visited]
              (cond
                (= current end) 1
                (visited current) 0
                :else
                (let [new-visited (conj visited current)
                      result (->> (uber/successors g current)
                                  (remove visited)
                                  (map #(count-paths % new-visited))
                                  (reduce + 0))]
                  result)))]
      (count-paths start #{}))))

(defn all-shortest-paths
  "Find all shortest paths from src to dest."
  [G src dest]
  (let [paths (all-paths G src dest)
        min-len (when (seq paths) (apply min (map count paths)))]
    (filter #(= min-len (count %)) paths)))

(defn to-graphml
  "Write a graph as GraphML to a file."
  [g out-file-name]
  (def mkeys
    [(hash-map :tag :key
               :attrs {:id        "d0"
                       :for       "node"
                       :attr.name "Text"
                       :attr.type "string"})])
  (def nodes
    (map #(hash-map :tag :node
                    :attrs {:id %}
                    :content [{:tag     :data
                               :attrs   {:key "d0"}
                               :content [(name %)]}])
         (uber/nodes g)))
  (def edges
    (map #(hash-map :tag :edge
                    :attrs {:source (:src %)
                            :target (:dest %)})
         (uber/edges g)))
  (def gml
    {:tag     :graphml
     :attrs   {:xmlns "http://graphml.graphdrawing.org/xmlns"}
     :content [{:tag     :graph
                :attrs   {:id          "G"
                          :edgedefault (if (uber/undirected-graph? g)
                                        "undirected" "directed")}
                :content (concat mkeys nodes edges)}]})
  (with-open [out (io/writer out-file-name)]
    (binding [*out* out]
      (xml/emit gml))))

;; The End
