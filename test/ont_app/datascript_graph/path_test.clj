(ns ont-app.datascript-graph.path-test
  (:require
   [clojure.test         :refer [deftest is testing]]
   [datascript.core      :as d]
   [ont-app.datascript-graph.edges :as edges]
   [ont-app.datascript-graph.core :as dsg]
   [ont-app.datascript-graph.path :as sut]))

(defn calc-edge-dist
  [g edges]
  (if (nil? edges)
    Integer/MAX_VALUE
    (->> edges
         (d/pull-many (:db g) [:weight])
         (map :weight)
         (reduce + 0))))

(defn edges->node-path
  [g edges]
  (->> edges
       (d/pull-many (:db g) [{::edges/to [::dsg/id]} :weight])
       (map #(update % ::edges/to ::dsg/id))))

(defn path-info
  [g source path]
  (-> {}
      (cond-> (not (string? path)) (assoc :dist  (calc-edge-dist g path)
                                          :nodes (->> path
                                                      (edges->node-path g)
                                                      (map ::edges/to)
                                                      (cons source)
                                                      vec)))))

(defn min-weight-successors
  [g node]
  (let [min-weight (fn [db a b]
                     (d/q '{:find  [(min ?dist) .]
                            :in    [?ma ?mb $ %]
                            :where [[?medge ::edges/from ?ma]
                                    [?medge ::edges/to ?mb]
                                    [?medge :weight ?dist]]}
                          a
                          b
                          db
                          edges/rules))]
    (edges/query g
              '{:find  [?from-id ?to-id ?edge ?id]
                :keys  [from to e id]
                :in    [?from min-weight]
                :where [[?edge ::edges/from ?from]
                        [?edge ::edges/to ?to]
                        [(min-weight $ ?from ?to) ?mdist]
                        [?edge :weight ?mdist]
                        [?edge ::dsg/id ?id]
                        [?from ::dsg/id ?from-id]
                        [?to ::dsg/id ?to-id]]}
              [::dsg/id node]
              min-weight)))

(deftest dijkstra-shortest-path-test
  (let [g (-> {:weight {:db/type :db.type/integer}}
              edges/make-graph
              (edges/add-edges [:a
                           :to
                           {:b {:weight 2}}
                           :to
                           {:b {:weight 1}
                            :c {:weight 1}
                            :d {:weight 1}}])
              (edges/add-edges [:b
                           :to
                           {:e {:weight 2}}]))]
    (let [source :a]
      (is (= {:a {:dist  0
                  :nodes [:a]}
              :b {:dist  1
                  :nodes [:a :b]}
              :c {:dist  1
                  :nodes [:a :c]}
              :d {:dist  1
                  :nodes [:a :d]}
              :e {:dist  3
                  :nodes [:a :b :e]}}
             (-> g
                 (sut/shortest-path source min-weight-successors calc-edge-dist)
                 (update-vals (partial path-info g source))))))
    (let [source :e]
      (is (= {:e {:dist  0
                  :nodes [:e]}}
             (-> g
                 (sut/shortest-path source min-weight-successors calc-edge-dist)
                 (update-vals (partial path-info g source)))))))
  ;; From https://brilliant.org/wiki/dijkstras-short-path-finder/#examples
  (let [g (-> (reduce edges/add-edges
                      (edges/make-graph {:weight {:db/type :db.type/integer}})
                      [[:a
                        :to
                        {:c {:weight 3}
                         :d {:weight 7}
                         :e {:weight 5}}]
                       [:c
                        :to
                        {:a {:weight 3}
                         :f {:weight 7}
                         :d {:weight 1}}]
                       [:d
                        :to
                        {:a {:weight 7}
                         :c {:weight 1}
                         :f {:weight 2}
                         :g {:weight 1}
                         :h {:weight 3}
                         :e {:weight 3}}]
                       [:e
                        :to
                        {:a {:weight 5}
                         :d {:weight 3}
                         :h {:weight 2}}]
                       [:f
                        :to
                        {:c {:weight 7}
                         :d {:weight 2}
                         :g {:weight 2}
                         :i {:weight 1}}]
                       [:g
                        :to
                        {:d {:weight 1}
                         :f {:weight 2}
                         :h {:weight 3}
                         :i {:weight 3}
                         :b {:weight 2}}]
                       [:h
                        :to
                        {:d {:weight 3}
                         :e {:weight 2}
                         :g {:weight 3}
                         :b {:weight 4}}]
                       [:i
                        :to
                        {:f {:weight 1}
                         :g {:weight 3}
                         :b {:weight 5}}]]))
        source :a
        target :b]
    (is (= {:dist  7
            :nodes [:a :c :d :g :b]}
           (-> g
               (sut/shortest-path source min-weight-successors calc-edge-dist)
               target
               (->> (path-info g source)))))))

(deftest bellman-ford-shortest-path-test
  (let [g (-> {:weight {:db/type :db.type/integer}}
              edges/make-graph
              (edges/add-edges [:a
                           :to
                           {:b {:weight 2}}
                           :to
                           {:b {:weight 1}
                            :c {:weight 1}
                            :d {:weight 1}}])
              (edges/add-edges [:b
                           :to
                           {:e {:weight 2}}]))]
    (let [source :a]
      (is (= {:a {:dist  0
                  :nodes [:a]}
              :b {:dist  1
                  :nodes [:a :b]}
              :c {:dist  1
                  :nodes [:a :c]}
              :d {:dist  1
                  :nodes [:a :d]}
              :e {:dist  3
                  :nodes [:a :b :e]}}
             (-> g
                 (sut/shortest-path source
                                    min-weight-successors
                                    calc-edge-dist
                                    :alg
                                    ::sut/bellman-ford)
                 (update-vals (partial path-info g source))))))
    (let [source :e]
      (is (= {:e {:dist  0
                  :nodes [:e]}}
             (-> g
                 (sut/shortest-path source
                                    min-weight-successors
                                    calc-edge-dist
                                    :alg
                                    ::sut/bellman-ford)
                 (update-vals (partial path-info g source)))))))
  (testing "Detect negative cycles"
   (let [g (-> {:weight {:db/type :db.type/integer}}
               edges/make-graph
               (edges/add-edges [:a
                            :to
                            {:b {:weight 2}}
                            :to
                            {:b {:weight 1}
                             :c {:weight 1}
                             :d {:weight 1}}])
               (edges/add-edges [:b
                            :to
                            {:e {:weight 2}
                             :c {:weight -2}}])
               (edges/add-edges [:c
                            :to
                            {:a {:weight -2}}]))]
     (is (= "Negative weight cycle"
            (try (sut/shortest-path g
                                    :a
                                    min-weight-successors
                                    calc-edge-dist
                                    :detect-neg?
                                    true)
                 (catch clojure.lang.ExceptionInfo e (ex-message e)))))))
  ;; From https://brilliant.org/wiki/dijkstras-short-path-finder/#examples
  (let [g      (reduce edges/add-edges
                       (edges/make-graph {:weight {:db/type :db.type/integer}})
                       [[:a
                         :to
                         {:c {:weight 3}
                          :d {:weight 7}
                          :e {:weight 5}}]
                        [:c
                         :to
                         {:a {:weight 3}
                          :f {:weight 7}
                          :d {:weight 1}}]
                        [:d
                         :to
                         {:a {:weight 7}
                          :c {:weight 1}
                          :f {:weight 2}
                          :g {:weight 1}
                          :h {:weight 3}
                          :e {:weight 3}}]
                        [:e
                         :to
                         {:a {:weight 5}
                          :d {:weight 3}
                          :h {:weight 2}}]
                        [:f
                         :to
                         {:c {:weight 7}
                          :d {:weight 2}
                          :g {:weight 2}
                          :i {:weight 1}}]
                        [:g
                         :to
                         {:d {:weight 1}
                          :f {:weight 2}
                          :h {:weight 3}
                          :i {:weight 3}
                          :b {:weight 2}}]
                        [:h
                         :to
                         {:d {:weight 3}
                          :e {:weight 2}
                          :g {:weight 3}
                          :b {:weight 4}}]
                        [:i
                         :to
                         {:f {:weight 1}
                          :g {:weight 3}
                          :b {:weight 5}}]])
        source :a
        target :b]
    (is (= {:dist  7
            :nodes [:a :c :d :g :b]}
           (-> g
               (sut/shortest-path source
                                  min-weight-successors
                                  calc-edge-dist
                                  :alg
                                  ::sut/bellman-ford)
               target
               (->> (path-info g source)))))))

(deftest johnson-all-pairs-shortest-path
  (let [g (-> {:weight {:db/type :db.type/integer}}
              edges/make-graph
              (edges/add-edges [:a
                           :to
                           {:b {:weight 2}}
                           :to
                           {:b {:weight 1}
                            :c {:weight 1}
                            :d {:weight 1}}])
              (edges/add-edges [:b
                           :to
                           {:e {:weight 2}}]))]
    (is (= {:a {:a {:dist  0
                    :nodes [:a]}
                :b {:dist  1
                    :nodes [:a :b]}
                :c {:dist  1
                    :nodes [:a :c]}
                :d {:dist  1
                    :nodes [:a :d]}
                :e {:dist  3
                    :nodes [:a :b :e]}}
            :b {:b {:dist  0
                    :nodes [:b]}
                :e {:dist  2
                    :nodes [:b :e]}}
            :c {:c {:dist  0
                    :nodes [:c]}}
            :d {:d {:dist  0
                    :nodes [:d]}}
            :e {:e {:dist  0
                    :nodes [:e]}}}
           (-> g
               (sut/johnson-all-pairs-shortest-paths min-weight-successors
                                                     calc-edge-dist
                                                     :weight)
               (->> (map (juxt key
                               #(update-vals (val %)
                                             (partial path-info g (key %)))))
                    (into {}))))))
  (testing "Detect negative cycles"
   (let [g (-> {:weight {:db/type :db.type/integer}}
               edges/make-graph
               (edges/add-edges [:a
                            :to
                            {:b {:weight 2}}
                            :to
                            {:b {:weight 1}
                             :c {:weight 1}
                             :d {:weight 1}}])
               (edges/add-edges [:b
                            :to
                            {:e {:weight 2}
                             :c {:weight -2}}])
               (edges/add-edges [:c
                            :to
                            {:a {:weight -2}}]))]
     (is (= "Negative weight cycle"
            (try (sut/johnson-all-pairs-shortest-paths g
                                                       min-weight-successors
                                                       calc-edge-dist
                                                       :weight)
                 (catch clojure.lang.ExceptionInfo e (ex-message e)))))))
  ;; From https://brilliant.org/wiki/dijkstras-short-path-finder/#examples
  (let [g      (reduce edges/add-edges
                       (edges/make-graph {:weight {:db/type :db.type/integer}})
                       [[:a
                         :to
                         {:c {:weight 3}
                          :d {:weight 7}
                          :e {:weight 5}}]
                        [:c
                         :to
                         {:a {:weight 3}
                          :f {:weight 7}
                          :d {:weight 1}}]
                        [:d
                         :to
                         {:a {:weight 7}
                          :c {:weight 1}
                          :f {:weight 2}
                          :g {:weight 1}
                          :h {:weight 3}
                          :e {:weight 3}}]
                        [:e
                         :to
                         {:a {:weight 5}
                          :d {:weight 3}
                          :h {:weight 2}}]
                        [:f
                         :to
                         {:c {:weight 7}
                          :d {:weight 2}
                          :g {:weight 2}
                          :i {:weight 1}}]
                        [:g
                         :to
                         {:d {:weight 1}
                          :f {:weight 2}
                          :h {:weight 3}
                          :i {:weight 3}
                          :b {:weight 2}}]
                        [:h
                         :to
                         {:d {:weight 3}
                          :e {:weight 2}
                          :g {:weight 3}
                          :b {:weight 4}}]
                        [:i
                         :to
                         {:f {:weight 1}
                          :g {:weight 3}
                          :b {:weight 5}}]])
        source :a
        target :b]
    (is (= {:dist  7
            :nodes [:a :c :d :g :b]}
           (-> g
               (sut/johnson-all-pairs-shortest-paths min-weight-successors
                                                     calc-edge-dist
                                                     :weight)
               source
               target
               (->> (path-info g source)))))))

(deftest breadth-first-shortest-path-test
  (testing "Any successor-fn, e.g. an adjacency map"
    (let [g {:a [:b :c]
             :b [:d]
             :c [:d :e]
             :d [:f]
             :e [:f]
             :f [:a]
             :x [:a]}]
      (is (= {:a [:a]
              :b [:a :b]
              :c [:a :c]
              :d [:a :b :d]
              :e [:a :c :e]
              :f [:a :b :d :f]}
             (sut/shortest-path g :a (fn [g node] (get g node)))))
      (is (= {:f [:f]
              :a [:f :a]
              :b [:f :a :b]
              :c [:f :a :c]
              :d [:f :a :b :d]
              :e [:f :a :c :e]}
             (sut/breadth-first-shortest-path g :f (fn [g node] (get g node)))))))
  (testing "Plain datascript db with ref attributes"
    (let [db    (d/db-with (d/empty-db {:name    {:db/unique :db.unique/identity}
                                        :to      {:db/valueType   :db.type/ref
                                                  :db/cardinality :db.cardinality/many}
                                        :also-to {:db/valueType :db.type/ref}})
                           [{:name "a" :to [{:name "b"} {:name "c"}]}
                            {:name "b" :to [{:name "d"}]}
                            {:name "c" :also-to {:name "e"}}
                            {:name "d" :to [{:name "e"}]}])
          ->eid #(d/entid db [:name %])
          names (fn [paths]
                  (-> paths
                      (update-keys (comp :name (partial d/entity db)))
                      (update-vals (partial mapv
                                            (comp :name (partial d/entity db))))))]
      (is (= {"a" ["a"]
              "b" ["a" "b"]
              "c" ["a" "c"]
              "d" ["a" "b" "d"]
              "e" ["a" "b" "d" "e"]}
             (names (sut/shortest-path db (->eid "a") (sut/ref-successors :to)))))
      (is (= {"a" ["a"]
              "b" ["a" "b"]
              "c" ["a" "c"]
              "d" ["a" "b" "d"]
              "e" ["a" "c" "e"]}
             (names (sut/shortest-path db
                                       (->eid "a")
                                       (sut/ref-successors :to :also-to))))))))
