(ns pg-tester.params
  "infers parameter types from a parsed statement the way postgres does at prepare
  time, for ParameterMetaData. a parameter takes the type of the column or
  expression it is assigned to or compared with; anything else is text"
  (:require [pg-tester.names :as names]
            [pg-tester.types :as types]))

(defn- table-columns
  [db table]
  (when-let [k (and table (names/lookup db [:tables] table))]
    (into {} (map (juxt :name :type)) (get-in db [:tables k :columns]))))

(defn- source
  "a scope entry for a FROM or JOIN item; subqueries and CTEs have no known columns"
  [db {:keys [table alias]}]
  {:name (or alias (some-> table names/bare)) :columns (table-columns db table)})

(defn- column-type
  [scope [_ qualifier col]]
  (some (fn [{:keys [name columns]}]
          (when (or (nil? qualifier) (= qualifier name))
            (get columns col)))
        scope))

(defn- case-results
  [[_ _ whens else]]
  (cond-> (mapv second whens) else (conj else)))

(defn- expr-type
  [scope e]
  (when (vector? e)
    (case (first e)
      :col (column-type scope e)
      :cast (:type (nth e 2))
      :lit (nth e 2)
      :arith (or (expr-type scope (nth e 2)) (expr-type scope (nth e 3)))
      ;; these return the common type of their arguments
      :fn (when (#{"coalesce" "nullif" "greatest" "least"} (second e))
            (some #(expr-type scope %) (nth e 2)))
      :case (some #(expr-type scope %) (case-results e))
      nil)))

(defn- param-index
  [e]
  (when (and (vector? e) (= :param (first e)))
    (second e)))

(defn- assign!
  [found e t]
  (when-let [i (and t (param-index e))]
    (swap! found #(if (contains? % i) % (assoc % i t)))))

(defn- peers!
  "each parameter among exprs takes the type of the first expr with a known type"
  [found scope exprs]
  (when-let [t (some #(expr-type scope %) exprs)]
    (doseq [e exprs] (assign! found e t))))

(declare walk!)

(defn- statement-scope
  [db scope {:keys [from joins]}]
  (concat (keep #(some->> % (source db)) (cons from (map :item joins))) scope))

(defn- assign-columns!
  "parameters assigned directly to columns of the target table"
  [found target cols exprs]
  (doseq [[c e] (map vector cols exprs)]
    (assign! found e (get (:columns target) c))))

(defn- walk-statement!
  [found db scope {:keys [op] :as stmt}]
  (case op
    :select
    (let [scope (statement-scope db scope stmt)]
      (assign! found (:limit stmt) :int8)
      (assign! found (:offset stmt) :int8)
      (walk! found db scope (dissoc stmt :op)))

    :insert
    (let [target (source db stmt)
          cols (or (:columns stmt) (map :name (get-in db [:tables (names/lookup db [:tables] (:table stmt)) :columns])))
          scope (cons target scope)]
      (doseq [row (:rows stmt)] (assign-columns! found target cols row))
      (when-let [query (:select stmt)]
        (assign-columns! found target cols (map :expr (:items query))))
      (doseq [[c e] (get-in stmt [:on-conflict :sets])] (assign! found e (get (:columns target) c)))
      (walk! found db (cons (assoc target :name "excluded") scope) (dissoc stmt :op)))

    (:update :delete)
    (let [target (source db stmt)
          scope (statement-scope db (cons target scope) {:joins (:joins stmt)})]
      (doseq [[c e] (:sets stmt)] (assign! found e (get (:columns target) c)))
      (walk! found db scope (dissoc stmt :op)))

    (walk! found db scope (dissoc stmt :op))))

(defn- walk!
  [found db scope node]
  (cond
    (and (map? node) (#{:select :insert :update :delete} (:op node)))
    (walk-statement! found db scope node)

    (map? node)
    (doseq [v (vals node)] (walk! found db scope v))

    (vector? node)
    (do (case (first node)
          :cast (assign! found (second node) (:type (nth node 2)))
          (:cmp :arith) (peers! found scope (subvec node 2 4))
          (:contains :distinct-from) (peers! found scope (subvec node 1 3))
          :case (let [[_ operand whens] node]
                  (peers! found scope (case-results node))
                  (when operand (peers! found scope (cons operand (map first whens)))))
          :in (peers! found scope (cons (second node) (nth node 2)))
          :like (assign! found (nth node 2) :text)
          :quantified-array (let [[_ _ e arr] node]
                              (assign! found arr (some-> (expr-type scope e) types/array-of))
                              (assign! found e (some-> (expr-type scope arr) types/array-elem)))
          :fn (when (#{"coalesce" "nullif" "greatest" "least"} (second node))
                (peers! found scope (nth node 2)))
          nil)
        (doseq [child node] (walk! found db scope child)))

    (sequential? node)
    (doseq [child node] (walk! found db scope child))

    :else nil))

(defn param-types
  "the type of each parameter of a parsed statement, in order"
  [db stmt]
  (let [found (atom {})]
    (walk! found db () stmt)
    (mapv #(get @found % :text) (range 1 (inc (:param-count stmt 0))))))
