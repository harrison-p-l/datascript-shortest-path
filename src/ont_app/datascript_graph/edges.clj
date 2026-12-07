(ns ont-app.datascript-graph.edges
  "A minimal model for graphs with attributed edges on top of
  ont-app/datascript-graph.

  Each edge is its own entity that points at its endpoints, so edges can
  carry attributes such as `:weight`:

      [edge ::from subject]
      [edge ::to   object]   ; or [edge ::val object] when object is not a keyword
      [edge ::label predicate]
      [edge attr value] ...  ; any extra edge attributes"
  (:require
   [datascript.core               :as d]
   [ont-app.datascript-graph.core :as dsg]
   [ont-app.igraph.core           :as igraph]))

;;!zprint {:format :skip}
(def rules
  "Datalog rules available in `query`: `(node? ?x)` and `(edge ?s ?p ?o ?v ?e)`."
  '[[(edge ?s ?p ?o ?v ?e)
     [?e ::from ?s]
     (or-join [?e]
              [?e ::to ?o]
              [?e ::val ?v])
     [?e ::label ?p]]

    [(node? ?x)
     (or [_ ::from ?x]
         [_ ::to ?x])]])

(defn make-graph
  "Makes an empty datascript-graph with `schema` plus the edge attributes."
  [schema]
  (-> schema
      (merge {::from {:db/type :db.type/ref}
              ::to   {:db/type :db.type/ref}
              ::val  {:db/type :db.type/any}})
      dsg/make-graph))

(defn- edge-id
  [subject predicate object]
  (->> [subject object]
       (map #(if (keyword? %) (name %) %))
       (apply format "%s-%s-%s" (random-uuid))
       (keyword (name predicate))))

(defn- edge-triples
  [[s & p-os]]
  (->> (for [[p object-attrs] (partition 2 p-os)
             [o attrs]        (if (map? object-attrs)
                                object-attrs
                                [[object-attrs nil]])]
         (let [e (edge-id s p o)]
           (into [[e ::from s]
                  [e (if (keyword? o) ::to ::val) o]
                  [e ::label p]]
                 (map (partial into [e]))
                 attrs)))
       (reduce into [])))

(defn add-edges
  "Adds the edges going out of one subject to `g`.

  `edges` is `[subject predicate objects predicate objects ...]`, where
  `objects` is either a single object or a map of object to a map of edge
  attributes, e.g.

      [:a :to {:b {:weight 1}
               :c {:weight 2}}]"
  [g edges]
  (igraph/add g (edge-triples edges)))

(defn query
  "Runs datalog query `q` (map form) against `g`'s db with `rules` bound.
  `$` and `%` are prepended to the query's `:in`, so `xs` bind the rest."
  [g q & xs]
  (let [q (update q :in (fn [in] (into '[$ %] in)))]
    (apply d/q q (:db g) rules xs)))

(defn nodes
  "Returns the ids of every node that is the source or target of an edge."
  [g]
  (query g
         '{:find  [[?id ...]]
           :where [(node? ?node) [?node ::dsg/id ?id]]}))
