(ns ont-app.datascript-graph.path
  (:require
   [clojure.data.priority-map :as pm]
   [datascript.core           :as d]
   [fibonacci-heap.core       :as fh]
   [ont-app.datascript-graph.edges :as edges]
   [ont-app.igraph.core       :as igraph]))

(defn edges
  [g successor-fn]
  (->> g
       edges/nodes
       (mapcat successor-fn)))

(defn maybe-swap
  [update-state-fn path-fn dist-fn detect-neg? paths {:keys [from to e]}]
  (let [alt-path (some-> paths
                         (path-fn from)
                         (conj e))
        alt-dist (dist-fn alt-path)]
    (if (< alt-dist (dist-fn (path-fn paths to)))
      (do (when detect-neg? (throw (ex-info "Negative weight cycle" {})))
          (update-state-fn paths to alt-path alt-dist))
      paths)))

(defn dijkstra-shortest-path
  [_ paths successor-fn dist-fn & {:keys [use-priority-map?]}]
  (let [update-state-fn (fn [state to alt-path alt-dist]
                          (-> state
                              (assoc-in [:queue
                                         to]
                                        alt-dist)
                              (assoc-in [:paths to] alt-path)))]
    (loop [state {:paths paths
                  :queue (assoc (if use-priority-map?
                                  (pm/priority-map)
                                  (fh/make-heap))
                                (-> paths
                                    keys
                                    first)
                                0)
                  :seen  #{}}]
      (let [from  (-> state
                      :queue
                      peek
                      key)
            state (update state :seen conj from)
            state (->> from
                       successor-fn
                       (remove (comp (:seen state) :to))
                       (reduce (partial maybe-swap
                                        update-state-fn
                                        (fn [state n]
                                          (-> state
                                              :paths
                                              n))
                                        dist-fn
                                        false)
                               (update state :queue pop)))]
        (if (-> state
                :queue
                empty?)
          (:paths state)
          (recur state))))))

(defn bellman-ford-shortest-path
  [g paths successor-fn dist-fn & {:keys [skip-neg-detect?]}]
  (let [E (edges g successor-fn)
        n (-> g
              edges/nodes
              count)]
    (-> n
        (cond-> skip-neg-detect? dec)
        range
        (->> (map (partial = (dec n)))
             (reduce (fn [paths detect-neg?]
                       (->> E
                            (reduce (partial maybe-swap
                                             (fn [state to alt-path _]
                                               (assoc state to alt-path))
                                             (fn [state n] (state n))
                                             dist-fn
                                             detect-neg?)
                                    paths)))
                     paths)))))

(defn breadth-first-shortest-path
  "Shortest paths from `source` in an unweighted graph, by breadth-first search.

  `(successor-fn g node)` returns the nodes `node` has edges to. Returns a map
  from every node reachable from `source` to a vector of the nodes on a path
  with the fewest edges, from `source` to that node inclusive."
  [g source successor-fn]
  (loop [paths    {source [source]}
         frontier (conj clojure.lang.PersistentQueue/EMPTY source)]
    (if (empty? frontier)
      paths
      (let [node (peek frontier)
            new  (->> (successor-fn g node)
                      (remove #(contains? paths %))
                      distinct)]
        (recur (reduce (fn [paths n] (assoc paths n (conj (paths node) n)))
                       paths
                       new)
               (into (pop frontier) new))))))

(defn ref-successors
  "Returns a `successor-fn` for `breadth-first-shortest-path` over a plain
  datascript db: the successors of a node are the entity ids it points to
  through the ref attribute(s) `attrs`. Nodes are entity ids (pass `source`
  as an entity id too, e.g. `(d/entid db [:name \"a\"])`)."
  [& attrs]
  (fn [db node]
    (for [attr  attrs
          datom (d/datoms db :eavt node attr)]
      (:v datom))))

(defn shortest-path
  "Shortest paths from `source`.

  With `dist-fn`, the graph is weighted: see `dijkstra-shortest-path` and
  `bellman-ford-shortest-path` (`:alg ::bellman-ford` or `:detect-neg? true`).

  Without `dist-fn`, the graph is unweighted and `breadth-first-shortest-path`
  is used: `(successor-fn g node)` returns neighbor nodes, and each path is a
  vector of nodes from `source`."
  ([g source successor-fn]
   (breadth-first-shortest-path g source successor-fn))
  ([g
    source
    successor-fn
    dist-fn
    &
    {:keys [alg detect-neg?]
     :or   {alg ::dijkstra}}]
   (let [dist-fn      (partial dist-fn g)
         successor-fn (partial successor-fn g)
         paths        {source []}
         f            (if (or detect-neg? (= alg ::bellman-ford))
                        bellman-ford-shortest-path
                        dijkstra-shortest-path)]
     (-> g
         (f paths successor-fn dist-fn)))))

(defn johnson-all-pairs-shortest-paths
  "Finds the shortest paths between all pairs of nodes using Johnson's algorithm."
  [g successor-fn dist-fn w-label]
  (let [V         (edges/nodes g)
        re-weight (let [g  (->> V
                                (reduce (fn [m to] (assoc m to {w-label 0})) {})
                                (vector ::s :to)
                                (edges/add-edges g))
                        bf (shortest-path g
                                          ::s
                                          successor-fn
                                          dist-fn
                                          :alg                ::bellman-ford
                                          :detect-neg-cycles? true)]
                    (letfn [(h [node] (dist-fn g (get bf node)))]
                      (fn [a b weight] (- (+ weight (h a)) (h b)))))
        g         (->> (edges g (partial successor-fn g))
                       (reduce (fn [coll {:keys [from to id e]}]
                                 (->> [e]
                                      (dist-fn g)
                                      (re-weight from to)
                                      (vector id w-label)
                                      (conj coll)))
                               [])
                       (igraph/add g))]
    (reduce
     (fn [paths source]
       (assoc paths source (shortest-path g source successor-fn dist-fn)))
     {}
     V)))
