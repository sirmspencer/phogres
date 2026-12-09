(ns pg-tester.parse
  "translates jsqlparser statements into plain clojure data for the engine"
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [pg-tester.error :as err]
            [pg-tester.types :as types])
  (:import [net.sf.jsqlparser JSQLParserException]
           [net.sf.jsqlparser.expression AnyComparisonExpression ArrayConstructor ArrayExpression BinaryExpression IntervalExpression JsonExpression LambdaExpression BooleanValue CaseExpression CastExpression DateTimeLiteralExpression DoubleValue Function JdbcParameter LongValue NotExpression NullValue SignedExpression StringValue TimeKeyExpression WhenClause]
           [net.sf.jsqlparser.expression.operators.arithmetic Addition Concat Division Modulo Multiplication Subtraction]
           [net.sf.jsqlparser.expression.operators.conditional AndExpression OrExpression]
           [net.sf.jsqlparser.expression.operators.relational DoubleAnd JsonOperator]
           [net.sf.jsqlparser.expression.operators.relational Between EqualsTo ExistsExpression GreaterThan GreaterThanEquals InExpression IsNullExpression LikeExpression MinorThan MinorThanEquals NotEqualsTo ParenthesedExpressionList]
           [net.sf.jsqlparser.parser CCJSqlParserUtil]
           [net.sf.jsqlparser.schema Column Table]
           [net.sf.jsqlparser.statement.create.table CheckConstraint ColumnDefinition CreateTable ForeignKeyIndex Index]
           [net.sf.jsqlparser.statement.delete Delete ParenthesedDelete]
           [net.sf.jsqlparser.statement.drop Drop]
           [net.sf.jsqlparser.statement.insert Insert InsertConflictAction InsertConflictTarget ParenthesedInsert]
           [net.sf.jsqlparser.statement.update ParenthesedUpdate Update UpdateSet]
           [net.sf.jsqlparser.statement.select AllColumns AllTableColumns Distinct GroupByElement Join OrderByElement OrderByElement$NullOrdering ExceptOp IntersectOp LateralSubSelect MinusOp ParenthesedFromItem ParenthesedSelect PlainSelect Select SelectItem SetOperation SetOperationList TableFunction UnionOp Values WithItem]))

(defn ident
  "postgres folds unquoted identifiers to lower case"
  [^String s]
  (when s
    (if (and (> (count s) 1) (str/starts-with? s "\"") (str/ends-with? s "\""))
      (str/replace (subs s 1 (dec (count s))) "\"\"" "\"")
      (str/lower-case s))))

(defn qualified-ident
  "a possibly schema qualified identifier as schema.name, or name without a schema"
  [s]
  (str/join "." (map ident (take-last 2 (str/split (str/trim s) #"\.(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)")))))

(defn function-name
  "a function's name; built-ins live in pg_catalog, so that schema is implied"
  [^String n]
  (let [n (str/lower-case n)]
    (if (str/starts-with? n "pg_catalog.") (subs n 11) n)))

(defn table-name
  "a JSqlParser table's name, schema.name when written with a schema"
  [^Table t]
  (let [n (ident (.getName t))]
    (if-let [s (.getSchemaName t)]
      (str (ident s) "." n)
      n)))

(defn- syntax-error
  [^Exception e]
  (err/throw! "42601" "syntax error: %s" (or (some-> (.getCause e) .getMessage) (.getMessage e))))

(defn- parse-expression
  [^String s]
  (try (CCJSqlParserUtil/parseExpression s)
       (catch JSQLParserException e (syntax-error e))))

(defn parse-type
  [s]
  (let [s (-> s str/trim str/lower-case (str/replace #"\s+" " "))
        array? (boolean (re-find #"(\s*\[\d*\])+$|\s+array$" s))
        s (str/replace s #"(\s*\[\d*\])+$|\s+array$" "")
        [_ base args] (re-matches #"(.*?) ?(?:\((.*)\))?" s)
        ;; other names may be enum types, which the engine resolves against the db
        t (or (types/type-names base)
              (when (re-matches #"(?:[a-z_][a-z0-9_$]*\.)?[a-z_][a-z0-9_$]*" base) (keyword "enum" base))
              (err/throw! "42704" "type \"%s\" does not exist" base))]
    {:type (if array? (types/array-of t) t)
     :serial (contains? types/serial-names base)
     :args (when args (mapv #(Long/parseLong (str/trim %)) (str/split args #",")))}))

(defn- number-literal
  [^String s]
  (if (re-matches #"[+-]?\d+" s)
    (let [n (bigint (BigInteger. s))]
      (cond
        (<= Integer/MIN_VALUE n Integer/MAX_VALUE) [:lit (int n) :int4]
        (<= Long/MIN_VALUE n Long/MAX_VALUE) [:lit (long n) :int8]
        :else [:lit (BigDecimal. s) :numeric]))
    (let [d (BigDecimal. s)]
      [:lit (if (neg? (.scale d)) (.setScale d 0) d) :numeric])))

(declare expr plain-select binary present? from-item join-item strip-quotes)

(declare query insert update-statement delete-statement)

(defn- with-items
  "WITH queries. a data-modifying one carries its statement as :dml, which sees
  the WITH queries before it"
  [items]
  (when-let [items (seq items)]
    (let [parsed (mapv (fn [^WithItem w]
                         (let [st (.getStatement w)
                               item {:name (ident (.getName (.getAlias w)))
                                     :columns (some->> (seq (.getWithItemList w)) (mapv #(ident (str %))))
                                     :recursive (.isRecursive w)}]
                           (condp instance? st
                             ParenthesedSelect (assoc item :query (query (.getSelect w)))
                             ParenthesedInsert (assoc item :dml (insert (.getInsert ^ParenthesedInsert st)))
                             ParenthesedUpdate (assoc item :dml (update-statement (.getUpdate ^ParenthesedUpdate st)))
                             ParenthesedDelete (assoc item :dml (delete-statement (.getDelete ^ParenthesedDelete st)))
                             (err/unsupported "WITH query: %s" st))))
                       items)]
      (vec (map-indexed (fn [i item]
                          (cond-> item
                            (:dml item) (update :dml #(assoc % :with (not-empty (into (subvec parsed 0 i) (:with %)))))))
                        parsed)))))

(declare order-item)

(defn- query-tail
  "ORDER BY, LIMIT, OFFSET and WITH attached to a whole query"
  [^Select sel]
  (cond-> {}
    (present? (.getOrderByElements sel)) (assoc :order-by (mapv order-item (.getOrderByElements sel)))
    (some-> (.getLimit sel) .getRowCount) (assoc :limit (expr (.getRowCount (.getLimit sel))))
    (.getOffset sel) (assoc :offset (expr (.getOffset (.getOffset sel))))
    (present? (.getWithItemsList sel)) (assoc :with (with-items (.getWithItemsList sel)))))

(defn- set-query
  "INTERSECT binds tighter than UNION and EXCEPT, which group left to right"
  [^SetOperationList sl]
  (let [[q0 & qs] (mapv query (.getSelects sl))
        ops (map (fn [op]
                   {:set-op (condp instance? op
                              UnionOp :union
                              IntersectOp :intersect
                              ExceptOp :except
                              MinusOp :except)
                    :all (boolean (.isAll ^SetOperation op))})
                 (.getOperations sl))
        combine (fn [l op r] (merge {:op :select :left l :right r} op))
        terms (reduce (fn [acc [op q]]
                        (if (= :intersect (:set-op op))
                          (conj (pop acc) (update (peek acc) :q combine op q))
                          (conj acc {:op op :q q})))
                      [{:q q0}]
                      (map vector ops qs))]
    (merge (reduce (fn [l {:keys [op q]}] (combine l op q)) (:q (first terms)) (rest terms))
           (query-tail sl))))

(defn- values-rows
  [^Values v]
  (let [exprs (.getExpressions v)]
    (mapv #(if (instance? net.sf.jsqlparser.expression.operators.relational.ExpressionList %) (mapv expr %) [(expr %)])
          (if (instance? ParenthesedExpressionList exprs) [exprs] (vec exprs)))))

(defn- query
  "a select statement or a select inside another statement"
  [sel]
  (condp instance? sel
    PlainSelect (plain-select sel)
    Values {:op :select :values (values-rows sel)}
    SetOperationList (set-query sel)
    ParenthesedSelect (let [inner (query (.getSelect ^ParenthesedSelect sel))
                            tail (query-tail sel)]
                        (if (seq tail)
                          ;; (select ...) ORDER BY ... reads the inner query like a derived table
                          (merge {:op :select :items [{:kind :all}] :joins [] :order-by []
                                  :from {:subquery inner :alias "*subquery*"}}
                                 tail)
                          inner))
    (err/unsupported "query: %s" sel)))

(defn- row?
  [x]
  (and (vector? x) (= :row (first x))))

(defn- row-cmp
  "a comparison of two row constructors as comparisons of their fields. = and <>
  combine every field; the others compare left to right, as postgres does"
  [op [_ ls] [_ rs]]
  (when (not= (count ls) (count rs))
    (err/throw! "42601" "unequal number of entries in row expressions"))
  (let [pairs (map vector ls rs)]
    (case op
      := (reduce (fn [a b] [:and a b]) (map (fn [[l r]] [:cmp := l r]) pairs))
      :<> (reduce (fn [a b] [:or a b]) (map (fn [[l r]] [:cmp :<> l r]) pairs))
      (let [strict ({:<= :< :>= :>} op op)
            [last-l last-r] (last pairs)]
        (reduce (fn [acc [l r]] [:or [:cmp strict l r] [:and [:cmp := l r] acc]])
                [:cmp op last-l last-r]
                (reverse (butlast pairs)))))))

(defn- cmp
  "comparison, or a quantified comparison against a subquery (x op ANY/ALL (select ...))"
  [op ^BinaryExpression e]
  (let [r (.getRightExpression e)]
    (cond
      (instance? AnyComparisonExpression r)
      [:quantified op (expr (.getLeftExpression e))
       (query (.getSelect ^AnyComparisonExpression r))
       (if (= "ALL" (str (.getAnyType ^AnyComparisonExpression r))) :all :any)]
      ;; x = ANY(array) parses as a function call
      (and (instance? Function r)
           (#{"any" "some" "all"} (str/lower-case (.getName ^Function r)))
           (= 1 (count (.getParameters ^Function r))))
      [:quantified-array op (expr (.getLeftExpression e)) (expr (first (.getParameters ^Function r)))
       (if (= "all" (str/lower-case (.getName ^Function r))) :all :any)]
      :else (let [[_ _ l r :as c] (into [:cmp] (binary op e))]
              (if (and (row? l) (row? r)) (row-cmp op l r) c)))))

(defn- binary
  [op ^BinaryExpression e]
  [op (expr (.getLeftExpression e)) (expr (.getRightExpression e))])

(defn- subscript
  "x[i], or x[lo:hi] for a slice"
  [x e]
  (cond
    (and (instance? JsonExpression e) (= [":"] (map str (.getOperators ^JsonExpression e))))
    [:slice x (expr (.getExpression ^JsonExpression e)) (expr (.getKey ^java.util.Map$Entry (first (.getIdentList ^JsonExpression e))))]
    (instance? net.sf.jsqlparser.expression.NumericBind e)
    [:slice x nil [:lit (int (.getBindId ^net.sf.jsqlparser.expression.NumericBind e)) :int4]]
    :else [:subscript x (expr e)]))

(defn- subscripts
  [x ^ArrayConstructor ac]
  (reduce subscript x (.getExpressions ac)))

(defn- column-expr
  [^Column c]
  (let [n (.getColumnName c)
        qualifier (some-> (.getTable c) .getName ident)]
    (cond
      (and (nil? qualifier) (= "default" (str/lower-case n))) [:default]
      ;; keywords jsqlparser reads as column names
      (and (nil? qualifier) (#{"localtimestamp" "current_user" "session_user" "user" "current_schema" "current_catalog"} (str/lower-case n)))
      [:fn (str/lower-case n) []]
      (.getArrayConstructor c) (subscripts [:col qualifier (ident n)] (.getArrayConstructor c))
      :else [:col qualifier (ident n)])))

(defn- json-chain
  "applies e's json operators to base. jsqlparser nests chains to the right,
  j -> ('a' ->> 0), so nested keys are re-associated to the left"
  [base ^JsonExpression e]
  (reduce (fn [acc ^java.util.Map$Entry entry]
            (let [k (.getKey entry)
                  op (str (.getValue entry))]
              (if (instance? JsonExpression k)
                (json-chain [:json-op op acc (expr (.getExpression ^JsonExpression k))] k)
                [:json-op op acc (expr k)])))
          base
          (.getIdentList e)))

(defn- json-operator
  [^JsonOperator e]
  (let [l (expr (.getLeftExpression e))
        r (expr (.getRightExpression e))]
    (case (.getStringExpression e)
      "@>" [:contains l r]
      "?" [:json-exists l r :one]
      "?|" [:json-exists l r :any]
      "?&" [:json-exists l r :all]
      "<@" [:contains r l]
      "||" [:concat l r]
      "-" [:arith :- l r]
      (err/unsupported "operator %s" (.getStringExpression e)))))

(defn- interval-expr
  [^IntervalExpression e]
  (let [unit (some-> (.getIntervalType e) str/lower-case)
        x (if-let [p (.getParameter e)]
            [:lit (cond-> (strip-quotes p) unit (str " " unit)) :unknown]
            (expr (.getExpression e)))]
    [:cast x {:type :interval}]))

(defn- signed-expr
  [^SignedExpression e]
  (let [inner (.getExpression e)]
    (cond
      (= \+ (.getSign e)) (expr inner)
      (= \~ (.getSign e)) [:bit :not (expr inner)]
      (instance? LongValue inner) (number-literal (str "-" (.getStringValue ^LongValue inner)))
      (instance? DoubleValue inner) (number-literal (str "-" inner))
      :else [:neg (expr inner)])))

(declare order-item)

(declare function-call order-item)

(defn- window-bound
  [^net.sf.jsqlparser.expression.WindowOffset o]
  (when o
    (let [e (.getExpression o)]
      (case (str (.getType o))
        "CURRENT" {:kind :current}
        "PRECEDING" (if e {:kind :preceding :offset (expr e)} {:kind :unbounded-preceding})
        "FOLLOWING" (if e {:kind :following :offset (expr e)} {:kind :unbounded-following})
        (err/unsupported "window frame bound: %s" o)))))

(defn- window-frame
  [^net.sf.jsqlparser.expression.WindowElement w]
  (when w
    (when (.getExclusion w)
      (err/unsupported "window frame EXCLUDE"))
    (let [mode (keyword (str/lower-case (str (.getType w))))]
      (if-let [r (.getRange w)]
        {:mode mode :start (window-bound (.getStart r)) :end (window-bound (.getEnd r))}
        {:mode mode :start (window-bound (.getOffset w)) :end {:kind :current}}))))

(defn window-spec
  [partition order frame]
  {:partition (mapv expr (or partition []))
   :order (mapv order-item (or order []))
   :frame (window-frame frame)})

(defn- analytic-expr
  "aggregate FILTER clauses and window function calls"
  [^net.sf.jsqlparser.expression.AnalyticExpression e]
  (let [fname (function-name (.getName e))
        x (.getExpression e)
        args (if (or (.isAllColumns e) (instance? AllColumns x))
               :star
               (mapv expr (remove nil? [x (.getOffset e) (.getDefaultValue e)])))
        filter (some-> (.getFilterExpression e) expr)
        order-by (some->> (seq (.getFuncOrderBy e)) (mapv order-item))
        flag (when (.isDistinct e) :distinct)]
    (case (str (.getType e))
      "FILTER_ONLY" [:fn fname args flag order-by filter]
      "OVER" [:window {:fn fname :args args :distinct (.isDistinct e) :filter filter :order-by order-by
                       :window-name (some-> (.getWindowName e) ident)
                       :spec (window-spec (.getPartitionExpressionList e) (.getOrderByElements e) (.getWindowElement e))}]
      (err/unsupported "%s" e))))

(defn- keyword-args
  "postgres keyword argument forms: substring(s from a for b), position(a in s), overlay(...)"
  [fname ^Function f]
  (let [np (.getNamedParameters f)
        args (zipmap (map #(str/lower-case (str %)) (.getNames np)) (map expr (.getExpressions np)))
        base (get args "")]
    (case fname
      "substring" (cond
                    (and (args "from") (args "for")) [:fn "substring" [base (args "from") (args "for")]]
                    (args "from") [:fn "substring" [base (args "from")]]
                    (args "for") [:fn "substring" [base [:lit (int 1) :int4] (args "for")]]
                    :else (err/unsupported "substring form: %s" f))
      "position" [:fn "position" [base (args "in")]]
      "overlay" [:fn "overlay" (cond-> [base (args "placing") (args "from")] (args "for") (conj (args "for")))]
      (err/unsupported "function syntax: %s" f))))

(defn- function-expr
  [^Function f]
  (let [params (seq (.getParameters f))
        order-by (some->> (seq (.getOrderByElements f)) (mapv order-item))]
    (if (and (nil? params) (.getNamedParameters f))
      (keyword-args (function-name (.getName f)) f)
      (function-call f params order-by))))

(defn- function-call
  [^Function f params order-by]
  (cond-> [:fn (function-name (.getName f))
           (if (or (.isAllColumns f) (instance? AllColumns (first params)))
             :star
             (mapv expr params))]
    (or (.isDistinct f) order-by) (conj (when (.isDistinct f) :distinct))
    order-by (conj order-by)))

(defn- time-key-expr
  [^TimeKeyExpression e]
  (let [k (str/lower-case (.getStringValue e))]
    (case k
      ("current_timestamp" "current_date") [:fn k []]
      (err/unsupported "%s" k))))

(defn- strip-quotes
  [s]
  (let [s (str s)]
    (if (and (str/starts-with? s "'") (str/ends-with? s "'") (> (count s) 1))
      (str/replace (subs s 1 (dec (count s))) "''" "'")
      s)))

(defn- like-expr
  [^LikeExpression e]
  (let [kw (str/upper-case (str (.getLikeKeyWord e)))]
    (when-not (#{"LIKE" "ILIKE" "SIMILAR_TO"} kw)
      (err/unsupported "%s" kw))
    [:like (expr (.getLeftExpression e)) (expr (.getRightExpression e))
     {:case-insensitive (= kw "ILIKE")
      :similar (= kw "SIMILAR_TO")
      :negated (.isNot e)
      :escape (if-let [esc (.getEscape e)] (strip-quotes esc) "\\")}]))

(defn- in-expr
  [^InExpression e]
  (let [right (.getRightExpression e)]
    (cond
      (instance? ParenthesedSelect right)
      (let [test [:quantified := (expr (.getLeftExpression e)) (query right) :any]]
        (if (.isNot e) [:not test] test))
      (instance? ParenthesedExpressionList right)
      (let [x (expr (.getLeftExpression e))
            ;; (a, b) IN ((1, 2)) reads its one row as the list itself
            items (if (and (row? x) (= 1 (count right)) (not (instance? ParenthesedExpressionList (first right))))
                    [(expr right)]
                    (mapv expr right))]
        (if (row? x)
          (let [test (reduce (fn [a b] [:or a b]) (map #(row-cmp := x %) items))]
            (if (.isNot e) [:not test] test))
          [:in x items (.isNot e)]))
      :else (err/unsupported "IN %s" right))))

(defn- between-expr
  [^Between e]
  (when (.isUsingSymmetric e)
    (err/unsupported "BETWEEN SYMMETRIC"))
  (let [x (expr (.getLeftExpression e))
        test [:and
              [:cmp :>= x (expr (.getBetweenExpressionStart e))]
              [:cmp :<= x (expr (.getBetweenExpressionEnd e))]]]
    (if (.isNot e) [:not test] test)))

(defn- case-expr
  [^CaseExpression e]
  [:case
   (some-> (.getSwitchExpression e) expr)
   (mapv (fn [^WhenClause w] [(expr (.getWhenExpression w)) (expr (.getThenExpression w))])
         (.getWhenClauses e))
   (some-> (.getElseExpression e) expr)])

(defn expr
  [e]
  (condp instance? e
    NullValue [:lit nil :unknown]
    LongValue (number-literal (.getStringValue ^LongValue e))
    DoubleValue (number-literal (str e))
    StringValue [:lit (str/replace (.getValue ^StringValue e) "''" "'") :unknown]
    BooleanValue [:lit (.getValue ^BooleanValue e) :bool]
    JdbcParameter [:param (.getIndex ^JdbcParameter e)]
    Column (column-expr e)
    ParenthesedExpressionList (if (= 1 (count e))
                                (expr (first e))
                                [:row (mapv expr e)])
    NotExpression [:not (expr (.getExpression ^NotExpression e))]
    AndExpression (binary :and e)
    OrExpression (binary :or e)
    EqualsTo (cmp := e)
    NotEqualsTo (cmp :<> e)
    GreaterThan (cmp :> e)
    GreaterThanEquals (cmp :>= e)
    MinorThan (cmp :< e)
    MinorThanEquals (cmp :<= e)
    ParenthesedSelect [:subquery (query e)]
    net.sf.jsqlparser.expression.operators.relational.Matches
    (let [^BinaryExpression x e]
      [:fn "@@" [(expr (.getLeftExpression x)) (expr (.getRightExpression x))]])
    ExistsExpression (let [test [:exists (query (.getRightExpression ^ExistsExpression e))]]
                       (if (.isNot ^ExistsExpression e) [:not test] test))
    Addition (into [:arith] (binary :+ e))
    Subtraction (into [:arith] (binary :- e))
    Multiplication (into [:arith] (binary :* e))
    Division (into [:arith] (binary :/ e))
    Modulo (into [:arith] (binary :% e))
    Concat (into [:concat] (rest (binary :|| e)))
    LikeExpression (like-expr e)
    InExpression (in-expr e)
    Between (between-expr e)
    CaseExpression (case-expr e)
    DateTimeLiteralExpression [:cast [:lit (strip-quotes (.getValue ^DateTimeLiteralExpression e)) :unknown]
                               (parse-type (str (.getType ^DateTimeLiteralExpression e)))]
    IsNullExpression [:is-null (expr (.getLeftExpression ^IsNullExpression e)) (.isNot ^IsNullExpression e)]
    CastExpression [:cast (expr (.getLeftExpression ^CastExpression e)) (parse-type (str (.getColDataType ^CastExpression e)))]
    SignedExpression (signed-expr e)
    TimeKeyExpression (time-key-expr e)
    Function (function-expr e)
    net.sf.jsqlparser.expression.AnalyticExpression (analytic-expr e)
    net.sf.jsqlparser.expression.ExtractExpression
    (let [^net.sf.jsqlparser.expression.ExtractExpression x e]
      [:fn "extract" [[:lit (str/lower-case (.getName x)) :unknown] (expr (.getExpression x))]])
    net.sf.jsqlparser.expression.TrimFunction
    (let [^net.sf.jsqlparser.expression.TrimFunction x e
          spec (some-> (.getTrimSpecification x) str str/upper-case)
          [chars s] (if (.getFromExpression x) [(.getExpression x) (.getFromExpression x)] [nil (.getExpression x)])]
      [:fn (case spec "LEADING" "ltrim" "TRAILING" "rtrim" "btrim") (cond-> [(expr s)] chars (conj (expr chars)))])
    net.sf.jsqlparser.expression.operators.relational.RegExpMatchOperator
    (let [^net.sf.jsqlparser.expression.operators.relational.RegExpMatchOperator x e
          op (str (.getOperatorType x))]
      [:regex (expr (.getLeftExpression x)) (expr (.getRightExpression x))
       {:case-insensitive (str/includes? op "CASEINSENSITIVE") :negated (str/starts-with? op "NOT")}])
    net.sf.jsqlparser.expression.operators.relational.IsDistinctExpression
    (let [^BinaryExpression x e
          l (expr (.getLeftExpression x))
          r (expr (.getRightExpression x))
          negated (.isNot ^net.sf.jsqlparser.expression.operators.relational.IsDistinctExpression e)]
      (if (and (row? l) (row? r))
        (do (when (not= (count (second l)) (count (second r)))
              (err/throw! "42601" "unequal number of entries in row expressions"))
            ;; rows are distinct when any field is
            (cond-> (reduce (fn [a b] [:or a b]) (map (fn [a b] [:distinct-from a b false]) (second l) (second r)))
              negated (#(vector :not %))))
        [:distinct-from l r negated]))
    net.sf.jsqlparser.expression.operators.relational.IsBooleanExpression
    (let [^net.sf.jsqlparser.expression.operators.relational.IsBooleanExpression x e]
      [:is-bool (expr (.getLeftExpression x)) (.isTrue x) (.isNot x)])
    net.sf.jsqlparser.expression.operators.relational.IsUnknownExpression
    (let [^net.sf.jsqlparser.expression.operators.relational.IsUnknownExpression x e]
      [:is-null (expr (.getLeftExpression x)) (.isNot x)])
    net.sf.jsqlparser.expression.operators.arithmetic.BitwiseAnd (into [:bit] (binary :and e))
    net.sf.jsqlparser.expression.operators.arithmetic.BitwiseOr (into [:bit] (binary :or e))
    net.sf.jsqlparser.expression.operators.relational.Intersects
    (let [^BinaryExpression b e
          r (.getRightExpression b)]
      ;; jsqlparser reads j #- p as j # (-p); the planner decides by j's type
      (if (and (instance? SignedExpression r) (= \- (.getSign ^SignedExpression r)))
        [:hash-minus (expr (.getLeftExpression b)) (expr (.getExpression ^SignedExpression r)) (into [:bit] (binary :xor e))]
        (into [:bit] (binary :xor e))))
    net.sf.jsqlparser.expression.operators.arithmetic.BitwiseLeftShift (into [:bit] (binary :shl e))
    net.sf.jsqlparser.expression.operators.arithmetic.BitwiseRightShift (into [:bit] (binary :shr e))
    ;; ^ is exponentiation in postgres
    net.sf.jsqlparser.expression.operators.arithmetic.BitwiseXor (let [[_ l r] (binary :pow e)] [:fn "^" [l r]])
    net.sf.jsqlparser.expression.CollateExpression (expr (.getLeftExpression ^net.sf.jsqlparser.expression.CollateExpression e))
    net.sf.jsqlparser.expression.TimezoneExpression
    (let [^net.sf.jsqlparser.expression.TimezoneExpression x e]
      (reduce (fn [acc z] [:fn "timezone" [(expr z) acc]]) (expr (.getLeftExpression x)) (.getTimezoneExpressions x)))
    ArrayConstructor [:array (mapv expr (.getExpressions ^ArrayConstructor e))]
    ArrayExpression (let [^ArrayExpression a e]
                      (when (or (.getStartIndexExpression a) (.getStopIndexExpression a))
                        (err/unsupported "array slices"))
                      (subscript (expr (.getObjExpression a)) (.getIndexExpression a)))
    JsonExpression (json-chain (expr (.getExpression ^JsonExpression e)) e)
    JsonOperator (json-operator e)
    DoubleAnd [:overlap (expr (.getLeftExpression ^DoubleAnd e)) (expr (.getRightExpression ^DoubleAnd e))]
    IntervalExpression (interval-expr e)
    ;; inside function arguments jsqlparser reads col -> 'k' as a lambda
    LambdaExpression (let [^LambdaExpression l e
                           ids (.getIdentifiers l)
                           body (.getExpression l)
                           base [:col nil (ident (first ids))]]
                       (when-not (= 1 (count ids))
                         (err/unsupported "expression: %s" e))
                       (if (instance? JsonExpression body)
                         (json-chain [:json-op "->" base (expr (.getExpression ^JsonExpression body))] body)
                         [:json-op "->" base (expr body)]))
    (err/unsupported "expression: %s" e)))

;; jsqlparser hands column constraints back as loose tokens
(defn- spec-start?
  [tok]
  (let [u (str/upper-case tok)]
    (or (#{"NOT" "NULL" "PRIMARY" "UNIQUE" "DEFAULT" "CHECK" "CONSTRAINT"} u)
        (str/starts-with? u "GENERATED")
        (str/starts-with? u "REFERENCES"))))

(defn- reference-action
  [s]
  (case (some-> s str/upper-case (str/replace #"\s+" " "))
    (nil "NO ACTION") :no-action
    "RESTRICT" :restrict
    "CASCADE" :cascade
    "SET NULL" :set-null
    "SET DEFAULT" :set-default
    (err/unsupported "referential action %s" s)))

(def ^:private references-pattern
  #"(?is)REFERENCES\s+((?:\"[^\"]+\"|[\w$]+)(?:\.(?:\"[^\"]+\"|[\w$]+))?)\s*(?:\(([^)]*)\))?((?:\s+ON\s+(?:DELETE|UPDATE)\s+(?:CASCADE|RESTRICT|NO\s+ACTION|SET\s+NULL|SET\s+DEFAULT))*)\s*")

(defn- column-reference
  "jsqlparser hands back a column's REFERENCES clause as one token"
  [tok]
  (if-let [[_ table cols actions] (re-matches references-pattern tok)]
    (let [action (fn [kind]
                   (some->> (re-find (re-pattern (str "(?i)ON\\s+" kind "\\s+(CASCADE|RESTRICT|NO\\s+ACTION|SET\\s+NULL|SET\\s+DEFAULT)")) actions)
                            second))]
      {:ref-table (qualified-ident table)
       :ref-columns (when cols (mapv (comp ident str/trim) (str/split cols #",")))
       :on-delete (reference-action (action "DELETE"))
       :on-update (reference-action (action "UPDATE"))})
    (err/unsupported "column constraint: %s" tok)))

(defn- column-def
  [^ColumnDefinition cd]
  (let [{:keys [type serial args]} (parse-type (str (.getColDataType cd)))]
    (loop [toks (seq (.getColumnSpecs cd))
           col {:name (ident (.getColumnName cd)) :type type :args args :serial serial :not-null serial}]
      (if-let [tok (first toks)]
        (let [u (str/upper-case tok)
              more (rest toks)
              skip (fn [w] (if (= w (some-> (first more) str/upper-case)) (rest more) more))
              pending (:pending-name col)
              named (fn [c] (cond-> c pending (assoc :name pending)))
              col (dissoc col :pending-name)]
          (cond
            (= u "CONSTRAINT") (recur (rest more) (assoc col :pending-name (ident (first more))))
            (= u "CHECK") (recur (rest more) (update col :checks (fnil conj [])
                                                     (named {:expr (expr (parse-expression (first more)))})))
            (str/starts-with? u "REFERENCES") (recur more (update col :references (fnil conj [])
                                                                  (cond-> (column-reference tok) pending (assoc :name pending))))
            (= u "NOT") (recur (skip "NULL") (assoc col :not-null true))
            (= u "NOT NULL") (recur more (assoc col :not-null true))
            (= u "NULL") (recur more col)
            (= u "PRIMARY") (recur (skip "KEY") (cond-> (assoc col :primary-key true) pending (assoc :pk-name pending)))
            (= u "PRIMARY KEY") (recur more (cond-> (assoc col :primary-key true) pending (assoc :pk-name pending)))
            (= u "UNIQUE") (recur more (cond-> (assoc col :unique true) pending (assoc :unique-name pending)))
            (= u "DEFAULT") (let [[dflt rst] (split-with (complement spec-start?) more)]
                              (recur rst (assoc col :default (expr (parse-expression (str/join " " dflt))))))
            (str/starts-with? u "GENERATED ALWAYS AS IDENTITY") (recur more (assoc col :identity :always :not-null true))
            (str/starts-with? u "GENERATED BY DEFAULT AS IDENTITY") (recur more (assoc col :identity :by-default :not-null true))
            :else (err/unsupported "column constraint: %s" (str/join " " toks))))
        col))))

(defn- table-constraint
  [^Index ix]
  (let [cols (mapv ident (.getColumnsNames ix))
        constraint-name (some-> (.getName ix) ident)]
    (case (some-> (.getType ix) str/upper-case)
      "PRIMARY KEY" {:type :primary-key :columns cols :name constraint-name}
      "UNIQUE" {:type :unique :columns cols :name constraint-name}
      (cond
        (instance? ForeignKeyIndex ix)
        (let [^ForeignKeyIndex fk ix]
          {:type :foreign-key
           :columns cols
           :name constraint-name
           :ref-table (table-name (.getTable fk))
           :ref-columns (some->> (seq (.getReferencedColumnNames fk)) (mapv ident))
           :on-delete (reference-action (some-> (.getOnDeleteReferenceOption fk) str))
           :on-update (reference-action (some-> (.getOnUpdateReferenceOption fk) str))})
        (instance? CheckConstraint ix)
        {:type :check :name constraint-name :expr (expr (.getExpression ^CheckConstraint ix))}
        :else (err/unsupported "table constraint: %s" ix)))))

(defn- create-table
  [^CreateTable ct]
  (when (.getSelect ct)
    (err/unsupported "CREATE TABLE AS"))
  {:op :create-table
   :table (table-name (.getTable ct))
   :if-not-exists (.isIfNotExists ct)
   :columns (mapv column-def (.getColumnDefinitions ct))
   :constraints (mapv table-constraint (.getIndexes ct))})

(defn- drop-statement
  [^Drop d]
  (when-not (#{"TABLE" "VIEW"} (str/upper-case (.getType d)))
    (err/unsupported "DROP %s" (.getType d)))
  {:op (if (= "VIEW" (str/upper-case (.getType d))) :drop-view :drop-table)
   :tables (mapv table-name (or (seq (.getNames d)) [(.getName d)]))
   :if-exists (.isIfExists d)
   :cascade (boolean (some #(= "cascade" (str/lower-case %)) (.getParameters d)))})

(defn- select-item
  [^SelectItem si]
  (let [e (.getExpression si)]
    (cond
      (instance? AllTableColumns e) {:kind :all :table (ident (.getName (.getTable ^AllTableColumns e)))}
      (instance? AllColumns e) {:kind :all}
      :else {:kind :expr :expr (expr e) :alias (some-> (.getAlias si) .getName ident)})))

(defn- update-sets
  [sets]
  (vec (mapcat (fn [^UpdateSet us]
                 (let [cols (.getColumns us)
                       vals (.getValues us)]
                   (when-not (= (count cols) (count vals))
                     (err/throw! "42601" "number of columns does not match number of values"))
                   (map (fn [^Column c v] [(ident (.getColumnName c)) (expr v)]) cols vals)))
               sets)))

(defn- on-conflict
  [^Insert ins]
  (when-let [^InsertConflictAction action (.getConflictAction ins)]
    (let [^InsertConflictTarget target (.getConflictTarget ins)
          update? (= "DO_UPDATE" (str (.getConflictActionType action)))]
      (when (and update? (nil? target))
        (err/throw! "42601" "ON CONFLICT DO UPDATE requires inference specification or constraint name"))
      (when (some-> target .getIndexExpression)
        (err/unsupported "ON CONFLICT on an expression"))
      {:target (when target
                 (if-let [c (.getConstraintName target)]
                   {:constraint (ident c)}
                   {:columns (mapv ident (.getIndexColumnNames target))
                    :where (some-> (.getWhereExpression target) expr)}))
       :action (if update? :update :nothing)
       :sets (when update? (update-sets (.getUpdateSets action)))
       :where (some-> (.getWhereExpression action) expr)})))

(defn- insert
  [^Insert ins]
  (let [source (.getSelect ins)
        source (if (instance? ParenthesedSelect source) (.getSelect ^ParenthesedSelect source) source)]
    (merge
     {:op :insert
      :table (table-name (.getTable ins))
      :alias (some-> (.getAlias (.getTable ins)) .getName ident)
      :on-conflict (on-conflict ins)
      :columns (some->> (.getColumns ins) (mapv #(ident (.getColumnName ^Column %))))
      :returning (some->> (.getReturningClause ins) (mapv select-item))}
     (cond
       (instance? Values source) (let [exprs (.getExpressions ^Values source)]
                                   {:rows (mapv #(mapv expr %)
                                                (if (instance? ParenthesedExpressionList exprs) [exprs] (vec exprs)))})
       :else {:select (query source)})
     (when-let [w (with-items (.getWithItemsList ins))] {:with w}))))

(defn- present?
  [v]
  (if (instance? java.util.Collection v) (seq v) (some? v)))

(defn- table-ref
  [^Table t]
  {:table (table-name t)
   :alias (some-> (.getAlias t) .getName ident)})

(defn- update-statement
  [^Update u]
  (when (present? (.getStartJoins u))
    (err/unsupported "UPDATE ... JOIN"))
  (merge (table-ref (.getTable u))
         (when-let [w (with-items (.getWithItemsList u))] {:with w})
         (when-let [fi (.getFromItem u)]
           {:joins (into [{:kind :cross :item (from-item fi)}] (map join-item (.getJoins u)))})
         {:op :update
          :sets (update-sets (.getUpdateSets u))
          :where (some-> (.getWhere u) expr)
          :returning (some->> (.getReturningClause u) (mapv select-item))}))

(defn- delete-statement
  [^Delete d]
  (when (present? (.getTables d))
    (err/unsupported "multi-table DELETE"))
  (merge (table-ref (.getTable d))
         (when-let [w (with-items (.getWithItemsList d))] {:with w})
         (when (or (present? (.getUsingFromItemList d)) (present? (.getJoins d)))
           {:joins (into (mapv (fn [fi] {:kind :cross :item (from-item fi)}) (.getUsingFromItemList d))
                         (map join-item (.getJoins d)))})
         {:op :delete
          :where (some-> (.getWhere d) expr)
          :returning (some->> (.getReturningClause d) (mapv select-item))}))

;; jsqlparser can't parse RESTART IDENTITY, and truncate is simple enough to match directly
(def ^:private truncate-pattern
  #"(?is)\s*truncate\s+(?:table\s+)?(?:only\s+)?(.+?)(?:\s+(restart|continue)\s+identity)?(?:\s+(cascade|restrict))?\s*;?\s*")

(defn- truncate-statement
  [sql]
  (when-let [[_ names identity cascade] (re-matches truncate-pattern sql)]
    {:op :truncate
     :tables (mapv qualified-ident
                   (str/split names #","))
     :restart-identity (= "restart" (some-> identity str/lower-case))
     :cascade (= "cascade" (some-> cascade str/lower-case))}))

(defn- table-function
  "unnest in FROM reads like a LATERAL subquery over the set returning function;
  a single column takes the table alias as its name"
  [^TableFunction fi {:keys [alias columns] :as named}]
  (let [[_ fname args :as f] (expr (.getFunction fi))
        ordinality (= "ordinality" (some-> (.getWithClause fi) str/lower-case))]
    (when-not (and (= :fn (first f)) (= "unnest" fname))
      (err/unsupported "FROM item: %s" fi))
    (assoc named
           :alias (or alias "unnest")
           :columns (or columns (when (and alias (= 1 (count args))) [alias]))
           :lateral true
           :subquery {:srf {:args args :ordinality ordinality}})))

(defn- from-item
  [^net.sf.jsqlparser.statement.select.FromItem fi]
  (when fi
    (let [alias (.getAlias fi)
          named (cond-> {:alias (some-> alias .getName ident)}
                  (seq (some-> alias .getAliasColumns))
                  (assoc :columns (mapv #(ident (.-name ^net.sf.jsqlparser.expression.Alias$AliasColumn %)) (.getAliasColumns alias))))]
      (cond
        (instance? Table fi) (assoc named :table (table-name fi))
        (instance? LateralSubSelect fi) (assoc named :subquery (query (.getSelect ^ParenthesedSelect fi)) :lateral true)
        (instance? TableFunction fi) (table-function fi named)
        (instance? ParenthesedSelect fi) (assoc named :subquery (query (.getSelect ^ParenthesedSelect fi)))
        (and (instance? ParenthesedFromItem fi)
             (empty? (.getJoins ^ParenthesedFromItem fi))
             (instance? Select (.getFromItem ^ParenthesedFromItem fi)))
        (assoc named :subquery (query (.getFromItem ^ParenthesedFromItem fi)))
        :else (err/unsupported "FROM item: %s" fi)))))

(defn- join-item
  [^Join j]
  {:kind (cond
           (or (.isCross j) (.isSimple j)) :cross
           (.isFull j) :full
           (.isRight j) :right
           (.isLeft j) :left
           :else :inner)
   :natural (.isNatural j)
   :item (from-item (.getRightItem j))
   :on (some->> (seq (.getOnExpressions j)) (map expr) (reduce (fn [a b] [:and a b])))
   :using (some->> (seq (.getUsingColumns j)) (mapv #(ident (.getColumnName ^Column %))))})

(defn- order-item
  [^OrderByElement o]
  {:expr (expr (.getExpression o))
   :asc (.isAsc o)
   :nulls (condp = (.getNullOrdering o)
            OrderByElement$NullOrdering/NULLS_FIRST :first
            OrderByElement$NullOrdering/NULLS_LAST :last
            nil)})

(defn- plain-select
  [^PlainSelect ps]
  (when (present? (some-> (.getGroupBy ps) .getGroupingSets))
    (err/unsupported "GROUPING SETS"))
  {:op :select
   :with (with-items (.getWithItemsList ps))
   :lock (when-let [m (.getForMode ps)]
           {:mode (keyword (str/replace (str/lower-case (str m)) "_" "-"))
            :skip-locked (.isSkipLocked ps)
            :nowait (.isNoWait ps)})
   :distinct (some? (.getDistinct ps))
   :distinct-on (some->> (.getDistinct ps) .getOnSelectItems (mapv #(expr (.getExpression ^SelectItem %))))
   :group-by (some->> (.getGroupBy ps) .getGroupByExpressionList (mapv expr))
   :having (some-> (.getHaving ps) expr)
   :items (mapv select-item (.getSelectItems ps))
   :from (from-item (.getFromItem ps))
   :joins (mapv join-item (.getJoins ps))
   :where (some-> (.getWhere ps) expr)
   :order-by (mapv order-item (.getOrderByElements ps))
   :windows (into {} (for [^net.sf.jsqlparser.expression.WindowDefinition d (.getWindowDefinitions ps)]
                       [(ident (.getWindowName d))
                        (window-spec (.getPartitionExpressionList d) (.getOrderByElements d) (.getWindowElement d))]))
   :limit (some-> (.getLimit ps) .getRowCount expr)
   :offset (some-> (.getOffset ps) .getOffset expr)})

(defn- statement->data
  [st]
  (condp instance? st
    CreateTable (create-table st)
    Drop (drop-statement st)
    Insert (insert st)
    Select (query st)
    Update (update-statement st)
    Delete (delete-statement st)
    (err/unsupported "statement: %s" (.getSimpleName (class st)))))

(defn- sub-query
  "parses the query of CREATE VIEW or CREATE TABLE AS"
  [^String sql]
  (let [st (try (CCJSqlParserUtil/parse sql)
                (catch JSQLParserException e (syntax-error e)))]
    (when-not (instance? Select st)
      (err/throw! "42601" "syntax error at or near \"%s\"" (first (str/split (str/trim sql) #"\s+"))))
    (statement->data st)))

(defn- param-count
  [data]
  (let [n (atom 0)]
    (walk/postwalk (fn [x]
                     (when (and (vector? x) (= :param (first x)))
                       (swap! n max (second x)))
                     x)
                   data)
    @n))

(defn split-statements
  "splits sql on top level semicolons, respecting quotes, dollar quotes and comments"
  [^String sql]
  (let [n (count sql)
        out (java.util.ArrayList.)
        sb (StringBuilder.)
        at (fn [i] (when (< i n) (.charAt sql (int i))))
        flush (fn [] (let [stmt (str/trim (str sb))]
                       (when-not (str/blank? stmt) (.add out stmt))
                       (.setLength sb 0)))]
    (loop [i 0]
      (if (>= i n)
        (do (flush) (vec out))
        (let [c (at i)]
          (cond
            (= c \;) (do (flush) (recur (inc i)))
            ;; pgjdbc reads ?? as a literal ? operator
            (and (= c \?) (= \? (at (inc i)))) (do (.append sb \?) (recur (+ i 2)))
            ;; quoted text runs to its closing quote; E'' strings allow backslash escapes
            (#{\' \"} c)
            (let [escapes (and (= c \') (pos? i) (#{\e \E} (at (dec i)))
                               (not (some-> (at (- i 2)) Character/isLetterOrDigit)))
                  end (loop [j (inc i)]
                        (cond
                          (>= j n) n
                          (and escapes (= \\ (at j))) (recur (+ j 2))
                          (and (= c (at j)) (= c (at (inc j)))) (recur (+ j 2))
                          (= c (at j)) (inc j)
                          :else (recur (inc j))))]
              (.append sb (subs sql i (min end n)))
              (recur end))
            (and (= c \-) (= \- (at (inc i))))
            (recur (or (str/index-of sql "\n" i) n))
            (and (= c \/) (= \* (at (inc i))))
            (recur (if-let [end (str/index-of sql "*/" (+ i 2))] (+ end 2) n))
            (= c \$)
            (if-let [tag (re-find #"^\$[A-Za-z_]*\$" (subs sql i))]
              (let [end (if-let [close (str/index-of sql tag (+ i (count tag)))] (+ close (count tag)) n)]
                (.append sb (subs sql i end))
                (recur end))
              (do (.append sb c) (recur (inc i))))
            ;; jsqlparser reads blank lines as a statement separator, so runs of
            ;; whitespace outside quotes collapse to their first character
            (and (Character/isWhitespace c) (pos? (.length sb))
                 (Character/isWhitespace (.charAt sb (dec (.length sb)))))
            (recur (inc i))
            :else (do (.append sb c) (recur (inc i)))))))))

(defn- path-list
  "the schemas of a search_path value, nil for DEFAULT. quoted strings are names as written"
  [v]
  (let [items (re-seq #"'(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|[^,\s]+" (str/trim v))]
    (when-not (and (= 1 (count items)) (= "default" (str/lower-case (first items))))
      (mapv #(if (str/starts-with? % "'")
               (str/replace (subs % 1 (dec (count %))) "''" "'")
               (ident %))
            items))))

(def ^:private control-patterns
  "statements handled by the connection rather than the engine"
  [[#"(?is)(begin|start\s+transaction)(\s+(work|transaction))?(\s+.*)?" (fn [_] {:op :begin})]
   [#"(?is)(commit|end)(\s+(work|transaction))?(\s+and\s+no\s+chain)?" (fn [_] {:op :commit})]
   [#"(?is)(rollback|abort)(\s+(work|transaction))?(\s+and\s+no\s+chain)?" (fn [_] {:op :rollback})]
   [#"(?is)rollback(\s+(work|transaction))?\s+to(\s+savepoint)?\s+(\S+)" (fn [m] {:op :rollback-to :name (ident (nth m 4))})]
   [#"(?is)savepoint\s+(\S+)" (fn [m] {:op :savepoint :name (ident (nth m 1))})]
   [#"(?is)release(\s+savepoint)?\s+(\S+)" (fn [m] {:op :release :name (ident (nth m 2))})]
   [#"(?is)set\s+(?:(session|local)\s+)?search_path\s*(?:to|=)\s*(.+)"
    (fn [[_ scope v]] {:op :set-path :local (= "local" (some-> scope str/lower-case)) :path (path-list v)})]
   [#"(?is)set\s+(?:(session|local)\s+)?schema\s+(.+)"
    (fn [[_ scope v]] {:op :set-path :local (= "local" (some-> scope str/lower-case)) :path (path-list v)})]
   [#"(?is)(?:reset\s+(?:search_path|all)|discard\s+all)" (fn [_] {:op :set-path :path nil})]
   [#"(?is)(set|reset|discard)\s+.*" (fn [_] {:op :set})]])

(defn- control-statement
  [sql]
  (let [sql (str/trim (str/replace sql #";\s*$" ""))]
    (some (fn [[re build]] (when-let [m (re-matches re sql)] (build (if (string? m) [m] m))))
          control-patterns)))

(def ^:private name-re "((?:\"[^\"]+\"|[\\w$]+)(?:\\.(?:\"[^\"]+\"|[\\w$]+))?)")

(defn- sequence-options
  "CREATE/ALTER SEQUENCE options as a map"
  [s]
  (let [num #(some-> % parse-long)]
    (loop [opts {} [t & more :as toks] (map str/lower-case (re-seq #"-?\d+|\"[^\"]+\"|[\w.]+" (or s "")))]
      (cond
        (nil? t) opts
        (= t "as") (recur (assoc opts :type (first more)) (rest more))
        (= t "increment") (let [more (if (= "by" (first more)) (rest more) more)]
                            (recur (assoc opts :increment (num (first more))) (rest more)))
        (= t "minvalue") (recur (assoc opts :min (num (first more))) (rest more))
        (= t "maxvalue") (recur (assoc opts :max (num (first more))) (rest more))
        (and (= t "no") (#{"minvalue" "maxvalue" "cycle"} (first more)))
        (recur (case (first more) "minvalue" (assoc opts :min nil) "maxvalue" (assoc opts :max nil) "cycle" (assoc opts :cycle false))
               (rest more))
        (= t "start") (let [more (if (= "with" (first more)) (rest more) more)]
                        (recur (assoc opts :start (num (first more))) (rest more)))
        (= t "restart") (let [more (if (= "with" (first more)) (rest more) more)
                              n (num (first more))]
                          (recur (assoc opts :restart (or n :start)) (if n (rest more) more)))
        (= t "cache") (recur opts (rest more))
        (= t "cycle") (recur (assoc opts :cycle true) more)
        (= t "owned") (recur opts (drop 2 more))
        :else (err/throw! "42601" "syntax error at or near \"%s\"" t)))))

(defn- enum-labels
  [s]
  (let [labels (mapv #(str/replace (second %) "''" "'") (re-seq #"'((?:[^']|'')*)'" s))]
    (when-not (= (str/replace s #"\s" "") (str/join "," (map #(str "'" (str/replace % "'" "''") "'") labels)))
      (err/throw! "42601" "syntax error in enum label list"))
    labels))

(def ^:private ddl-patterns
  "statements JSqlParser can't parse, matched by hand"
  [[#"(?is)show\s+search_path" (fn [_] {:op :show :name "search_path"})]
   [(re-pattern (str "(?is)alter\\s+(table|sequence|view|type)\\s+(if\\s+exists\\s+)?" name-re "\\s+set\\s+schema\\s+" name-re))
    (fn [[_ kind ie n schema]] {:op :set-schema :kind (keyword (str/lower-case kind)) :name (qualified-ident n)
                                :if-exists (some? ie) :schema (ident schema)})]
   [#"(?is)drop\s+schema\s+(if\s+exists\s+)?(.+?)(?:\s+(cascade|restrict))?"
    (fn [[_ ie names cascade]] {:op :drop-schema :names (mapv (comp ident str/trim) (str/split names #","))
                                :if-exists (some? ie) :cascade (= "cascade" (some-> cascade str/lower-case))})]
   [(re-pattern (str "(?is)alter\\s+schema\\s+" name-re "\\s+rename\\s+to\\s+" name-re))
    (fn [[_ n to]] {:op :rename-schema :name (ident n) :to (ident to)})]
   [(re-pattern (str "(?is)create\\s+(?:temp(?:orary)?\\s+|unlogged\\s+)?sequence\\s+(if\\s+not\\s+exists\\s+)?" name-re "(.*)"))
    (fn [[_ ine n opts]] {:op :create-sequence :name (qualified-ident n) :if-not-exists (some? ine) :options (sequence-options opts)})]
   [(re-pattern (str "(?is)alter\\s+sequence\\s+(if\\s+exists\\s+)?" name-re "(.*)"))
    (fn [[_ ie n opts]] {:op :alter-sequence :name (qualified-ident n) :if-exists (some? ie) :options (sequence-options opts)})]
   [(re-pattern (str "(?is)create\\s+type\\s+" name-re "\\s+as\\s+enum\\s*\\((.*)\\)"))
    (fn [[_ n labels]] {:op :create-type :name (qualified-ident n) :labels (enum-labels labels)})]
   [(re-pattern (str "(?is)alter\\s+type\\s+" name-re "\\s+add\\s+value\\s+(if\\s+not\\s+exists\\s+)?'((?:[^']|'')*)'(?:\\s+(before|after)\\s+'((?:[^']|'')*)')?"))
    (fn [[_ n ine label where neighbor]]
      {:op :alter-type :name (qualified-ident n) :if-not-exists (some? ine) :label (str/replace label "''" "'")
       :position (some-> where str/lower-case keyword) :neighbor (some-> neighbor (str/replace "''" "'"))})]
   [(re-pattern (str "(?is)alter\\s+type\\s+" name-re "\\s+rename\\s+value\\s+'((?:[^']|'')*)'\\s+to\\s+'((?:[^']|'')*)'"))
    (fn [[_ n from to]]
      {:op :rename-enum-value :name (qualified-ident n) :from (str/replace from "''" "'") :to (str/replace to "''" "'")})]
   [(re-pattern (str "(?is)create\\s+(?:(?:temp|temporary|unlogged)\\s+)?table\\s+(if\\s+not\\s+exists\\s+)?" name-re
                     "\\s*(?:\\(([^()]*)\\)\\s*)?as\\s+((?:select|with|values|table)\\b.*?|\\(.*?)(?:\\s+with\\s+(no\\s+)?data)?"))
    (fn [[_ ine n cols q no-data]]
      {:op :create-table-as :table (qualified-ident n) :if-not-exists (some? ine)
       :columns (some->> cols str/trim not-empty (#(str/split % #"\s*,\s*")) (mapv ident))
       :query (sub-query q) :with-data (nil? no-data)})]
   [(re-pattern (str "(?is)create\\s+(or\\s+replace\\s+)?(?:(?:temp|temporary)\\s+)?view\\s+" name-re
                     "\\s*(?:\\(([^()]*)\\)\\s*)?as\\s+(.+?)(?:\\s+with\\s+(?:(?:local|cascaded)\\s+)?check\\s+option)?"))
    (fn [[_ replace n cols q]]
      {:op :create-view :name (qualified-ident n) :replace (some? replace)
       :columns (some->> cols str/trim not-empty (#(str/split % #"\s*,\s*")) (mapv ident))
       :query (sub-query q)})]
   [#"(?is)drop\s+type\s+(if\s+exists\s+)?(.+?)(?:\s+(cascade|restrict))?"
    (fn [[_ ie names cascade]] {:op :drop-type :names (mapv qualified-ident (str/split names #","))
                                :if-exists (some? ie) :cascade (= "cascade" (some-> cascade str/lower-case))})]
   [#"(?is)drop\s+index\s+(?:concurrently\s+)?(if\s+exists\s+)?(.+?)(?:\s+(cascade|restrict))?"
    (fn [[_ ie names cascade]] {:op :drop-index :names (mapv qualified-ident (str/split names #","))
                                :if-exists (some? ie) :cascade (= "cascade" (some-> cascade str/lower-case))})]
   [#"(?is)drop\s+sequence\s+(if\s+exists\s+)?(.+?)(?:\s+(cascade|restrict))?"
    (fn [[_ ie names cascade]] {:op :drop-sequence :names (mapv qualified-ident (str/split names #","))
                                :if-exists (some? ie) :cascade (= "cascade" (some-> cascade str/lower-case))})]])

(defn- top-level-split
  "splits s on commas outside parentheses and quotes"
  [^String s]
  (loop [i 0 depth 0 quote nil start 0 out []]
    (if (>= i (count s))
      (conj out (subs s start))
      (let [c (.charAt s i)]
        (cond
          quote (recur (inc i) depth (if (= c quote) nil quote) start out)
          (#{\' \"} c) (recur (inc i) depth c start out)
          (= c \() (recur (inc i) (inc depth) nil start out)
          (= c \)) (recur (inc i) (dec depth) nil start out)
          (and (= c \,) (zero? depth)) (recur (inc i) depth nil (inc i) (conj out (subs s start i)))
          :else (recur (inc i) depth nil start out))))))

(defn- closing-paren
  "index of the parenthesis closing the one at open"
  [^String s open]
  (loop [i (inc open) depth 1 quote nil]
    (when (< i (count s))
      (let [c (.charAt s i)]
        (cond
          quote (recur (inc i) depth (if (= c quote) nil quote))
          (#{\' \"} c) (recur (inc i) depth c)
          (= c \() (recur (inc i) (inc depth) nil)
          (= c \)) (if (= 1 depth) i (recur (inc i) (dec depth) nil))
          :else (recur (inc i) depth nil))))))

(defn- index-element
  "one CREATE INDEX key: a column or an expression, ordering and operator class dropped"
  [s]
  (let [s (-> (str/trim s)
              (str/replace #"(?i)\s+nulls\s+(first|last)$" "")
              (str/replace #"(?i)\s+(asc|desc)$" "")
              (str/replace #"(?i)\s+collate\s+\S+$" "")
              (str/replace #"(?i)\s+[a-z_]+_ops$" ""))]
    (if (re-matches #"(?i)\"[^\"]+\"|[a-z_][\w$]*" s)
      {:column (ident s)}
      {:expr (expr (parse-expression s))})))

(defn- create-index
  [sql]
  (when-let [[_ unique ine idx-name table rest] (re-matches (re-pattern (str "(?is)create\\s+(unique\\s+)?index\\s+(?:concurrently\\s+)?(if\\s+not\\s+exists\\s+)?"
                                                                             "(?:" name-re "\\s+)?on\\s+(?:only\\s+)?" name-re "\\s*(?:using\\s+\\w+\\s*)?(\\(.*)"))
                                                            sql)]
    (let [close (or (closing-paren rest 0) (err/throw! "42601" "syntax error at end of input"))
          tail (str/trim (subs rest (inc close)))
          tail (str/replace tail #"(?is)^include\s*\([^)]*\)\s*" "")
          tail (str/replace tail #"(?is)^with\s*\([^)]*\)\s*" "")
          where (when-let [[_ w] (re-matches #"(?is)where\s+(.+)" tail)] w)]
      (when (and (seq tail) (not where))
        (err/throw! "42601" "syntax error at or near \"%s\"" (first (str/split tail #"\s+"))))
      {:op :create-index
       :name (some-> idx-name qualified-ident)
       :table (qualified-ident table)
       :unique (some? unique)
       :if-not-exists (some? ine)
       :elements (mapv index-element (top-level-split (subs rest 1 close)))
       :where (some-> where parse-expression expr)})))

(defn- table-fragment
  "parses column definitions or table constraints by wrapping them in CREATE TABLE"
  [s]
  (statement->data (try (CCJSqlParserUtil/parse (str "create table x__ (" s ")"))
                        (catch JSQLParserException e (syntax-error e)))))

(defn- alter-action
  [s]
  (let [s (str/trim s)
        m #(re-matches % s)]
    (if-let [[_ c] (m #"(?is)add\s+((?:constraint\s+|primary\s+key|unique\s*\(|foreign\s+key|check\s*\().*)")]
      {:action :add-constraint :constraint (first (:constraints (table-fragment (str "x__ int, " c))))}
      (if-let [[_ ine c] (m #"(?is)add\s+(?:column\s+)?(if\s+not\s+exists\s+)?(.*)")]
        {:action :add-column :if-not-exists (some? ine) :column (first (:columns (table-fragment c)))}
        (if-let [[_ ie n cascade] (m #"(?is)drop\s+constraint\s+(if\s+exists\s+)?(\S+)(?:\s+(cascade|restrict))?")]
          {:action :drop-constraint :name (ident n) :if-exists (some? ie) :cascade (= "cascade" (some-> cascade str/lower-case))}
          (if-let [[_ ie n cascade] (m #"(?is)drop\s+(?:column\s+)?(if\s+exists\s+)?(\S+)(?:\s+(cascade|restrict))?")]
            {:action :drop-column :column (ident n) :if-exists (some? ie) :cascade (= "cascade" (some-> cascade str/lower-case))}
            (if-let [[_ from to] (m #"(?is)rename\s+constraint\s+(\S+)\s+to\s+(\S+)")]
              {:action :rename-constraint :from (ident from) :to (ident to)}
              (if-let [[_ n] (m #"(?is)rename\s+to\s+(\S+)")]
                {:action :rename-table :to (qualified-ident n)}
                (if-let [[_ from to] (m #"(?is)rename\s+(?:column\s+)?(\S+)\s+to\s+(\S+)")]
                  {:action :rename-column :from (ident from) :to (ident to)}
                  (if-let [[_ c t using] (m #"(?is)alter\s+(?:column\s+)?(\S+)\s+(?:set\s+data\s+)?type\s+(.+?)(?:\s+using\s+(.+))?")]
                    (let [{:keys [type args]} (parse-type t)]
                      {:action :alter-type :column (ident c) :type type :args args :using (some-> using parse-expression expr)})
                    (if-let [[_ c e] (m #"(?is)alter\s+(?:column\s+)?(\S+)\s+set\s+default\s+(.+)")]
                      {:action :set-default :column (ident c) :default (expr (parse-expression e))}
                      (if-let [[_ c] (m #"(?is)alter\s+(?:column\s+)?(\S+)\s+drop\s+default")]
                        {:action :set-default :column (ident c) :default nil}
                        (if-let [[_ c sd] (m #"(?is)alter\s+(?:column\s+)?(\S+)\s+(set|drop)\s+not\s+null")]
                          {:action :not-null :column (ident c) :not-null (= "set" (str/lower-case sd))}
                          (err/unsupported "ALTER TABLE action: %s" s))))))))))))))

(defn- alter-table
  [sql]
  (when-let [[_ ie n rest] (re-matches (re-pattern (str "(?is)alter\\s+table\\s+(if\\s+exists\\s+)?(?:only\\s+)?" name-re "\\s+(.*)")) sql)]
    {:op :alter-table
     :table (qualified-ident n)
     :if-exists (some? ie)
     :actions (mapv alter-action (top-level-split rest))}))

(declare parse-one)

(defn- schema-elements
  "splits CREATE SCHEMA's element list before each top level CREATE or GRANT"
  [^String s]
  (let [n (count s)
        starts (loop [i 0 depth 0 quote nil out []]
                 (if (>= i n)
                   out
                   (let [c (.charAt s i)]
                     (cond
                       quote (recur (inc i) depth (if (= c quote) nil quote) out)
                       (#{\' \"} c) (recur (inc i) depth c out)
                       (= c \() (recur (inc i) (inc depth) nil out)
                       (= c \)) (recur (inc i) (dec depth) nil out)
                       (and (zero? depth)
                            (or (zero? i) (Character/isWhitespace (.charAt s (dec i))))
                            (re-find #"(?i)^(create|grant)\b" (subs s i)))
                       (recur (inc i) depth nil (conj out i))
                       :else (recur (inc i) depth nil out)))))]
    (mapv (fn [[a b]] (str/trim (subs s a b))) (partition 2 1 (conj starts n)))))

(defn- create-schema
  [sql]
  (when-let [[_ ine body] (re-matches #"(?is)create\s+schema\s+(if\s+not\s+exists\s+)?(.*)" sql)]
    (let [[_ n role elements] (re-matches (re-pattern (str "(?is)(?:(?!authorization\\s)" name-re ")?\\s*(?:authorization\\s+(\\S+))?\\s*(.*)")) body)
          schema (ident (or n role))
          elements (when-not (str/blank? elements)
                     (when-not (re-find #"(?i)^(create|grant)\b" elements)
                       (err/throw! "42601" "syntax error at or near \"%s\"" (first (str/split elements #"\s+"))))
                     (mapv (fn [e]
                             (when (re-find #"(?i)^grant\b" e)
                               (err/unsupported "GRANT"))
                             (parse-one e))
                           (schema-elements elements)))]
      (when-not schema
        (err/throw! "42601" "syntax error at end of input"))
      {:op :create-schema :name schema :if-not-exists (some? ine) :elements elements})))

(defn- ddl-statement
  [sql]
  (let [sql (str/trim (str/replace sql #";\s*$" ""))]
    (or (some (fn [[re build]] (some-> (re-matches re sql) build)) ddl-patterns)
        (create-schema sql)
        (create-index sql)
        (alter-table sql))))

(defn- parse-one
  [^String sql]
  (let [data (or (control-statement sql)
                 (ddl-statement sql)
                 (truncate-statement sql)
                 (statement->data (try (CCJSqlParserUtil/parse sql)
                                       (catch JSQLParserException e (syntax-error e)))))]
    (assoc data :param-count (param-count data))))

(defn- renumber-params
  [data offset]
  (if (zero? offset)
    data
    (walk/postwalk #(if (and (vector? %) (= :param (first %))) [:param (+ offset (second %))] %) data)))

(defn- parse*
  [^String sql]
  (let [parts (split-statements sql)]
    (if (> (count parts) 1)
      ;; parameters number across the whole script, as pgjdbc binds them
      (let [stmts (reduce (fn [acc part]
                            (let [offset (reduce + 0 (map :param-count acc))
                                  stmt (parse-one part)]
                              (conj acc (assoc (renumber-params stmt offset) :param-count (:param-count stmt)))))
                          []
                          parts)]
        {:op :script :statements stmts :param-count (reduce + 0 (map :param-count stmts))})
      (parse-one (or (first parts) sql)))))

(def parse
  "sql string -> statement map. memoized since tests prepare the same sql repeatedly"
  (memoize parse*))
