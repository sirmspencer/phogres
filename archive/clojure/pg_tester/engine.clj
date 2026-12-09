(ns pg-tester.engine
  "executes parsed statements against an immutable database value.
  execute returns the new database value plus any result set, so
  transactions are just a matter of which value gets kept."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [pg-tester.catalog :as catalog]
            [pg-tester.error :as err]
            [pg-tester.functions :as functions]
            [pg-tester.interval :as interval]
            [pg-tester.json :as json]
            [pg-tester.names :as names]
            [pg-tester.textsearch :as ts]
            [pg-tester.types :as types])
  (:import [java.math BigDecimal RoundingMode]
           [java.sql Timestamp]
           [java.util UUID]
           [java.util.regex Pattern]))

(defn empty-db
  []
  {:schemas #{"public"} :tables {} :sequences {} :indexes {} :types {} :views {}})

(defn- find-table
  [db table-name]
  (or (get-in db [:tables table-name])
      (when (get-in db [:views table-name])
        (err/unsupported "changing view \"%s\"" table-name))
      (err/throw! "42P01" "relation \"%s\" does not exist" table-name)))

(defn- resolve-type
  "an enum type named without a schema, or an array of one, as the type the path finds"
  [db t]
  (let [elem (types/array-elem t)
        n (types/enum-name (or elem t))]
    (if (or (nil? n) (names/qualified? n))
      t
      (if-let [k (names/lookup db [:types] n)]
        (cond-> (keyword "enum" k) elem types/array-of)
        t))))

(defn- sibling
  "n in the schema of key k"
  [k n]
  (if-let [s (names/schema-of k)] (names/qualify s (names/bare n)) n))

(defn- table-scope
  "column descriptors visible to expressions; :idx points into the row vector"
  [table source]
  (mapv (fn [col idx]
          {:source source :table (:name table) :name (:name col) :type (:type col) :idx idx})
        (:columns table)
        (range)))

(def ^:dynamic *outer-scopes*
  "scopes of enclosing queries, innermost first, visible to correlated subqueries"
  ())

(def ^:dynamic *correlated*
  "one flag per enclosing subquery, set when it reads a column of an outer query"
  ())

(def ^:dynamic *plan-db*
  "the db plans are built against, needed to plan subqueries inside expressions"
  nil)

(defn- find-column
  "the entry for a column reference in one scope, nil when it isn't there"
  [scope qualifier col-name]
  (or
   (when (nil? qualifier)
     (last (filter #(and (:merged %) (= col-name (:name %))) scope)))
   (let [hits (filterv #(and (not (:merged %))
                             (= col-name (:name %))
                             (or (nil? qualifier) (= qualifier (:source %))))
                       scope)]
     (case (count hits)
       0 nil
       1 (first hits)
       (err/throw! "42702" "column reference \"%s\" is ambiguous" col-name)))))

(defn- resolve-column
  "finds the scope entry for a column reference. columns merged by JOIN USING
  win for unqualified references; qualified references see the underlying columns.
  a column of an enclosing query comes back as {:outer depth :entry e}"
  [scope qualifier col-name]
  (or (find-column scope qualifier col-name)
      (first (keep-indexed (fn [d outer]
                             (when-let [e (find-column outer qualifier col-name)]
                               {:outer d :entry e}))
                           *outer-scopes*))
      (if (and qualifier (not-any? #(= qualifier (:source %)) (apply concat scope *outer-scopes*)))
        (err/throw! "42P01" "missing FROM-clause entry for table \"%s\"" qualifier)
        (err/throw! "42703" "column \"%s\" does not exist" (if qualifier (str qualifier "." col-name) col-name)))))

(defn- local-column
  "the entry for a column of this query, nil for a column of an enclosing query"
  [scope qualifier col-name]
  (let [col (resolve-column scope qualifier col-name)]
    (when-not (:outer col) col)))

(def ^:private subquery-ops #{:subquery :exists :quantified})

(defn- subquery-node?
  [x]
  (and (vector? x) (contains? subquery-ops (first x))))

(defn- contains-subquery?
  [ast]
  (boolean (or (subquery-node? ast) (and (vector? ast) (some contains-subquery? ast)))))

(defn- entry-fn
  "reads a scope entry's value from a row"
  [entry]
  (if-let [pick (:pick entry)]
    (fn [row _] (pick row))
    (let [idx (:idx entry)]
      (fn [row _] (nth row idx)))))

(defn- entry-idxs
  [entry]
  (or (:idxs entry) [(:idx entry)]))

;; expressions compile to {:f (fn [row ctx]) :type t}. a :dynamic type means
;; the type is only known at runtime, from the parameter value.

(def ^:dynamic *param-types*
  "parameter types for the statement being planned, like postgres types parameters at bind"
  nil)

(def ^:dynamic *agg-slots*
  "aggregate index -> {:idx :type}: where a group row holds each aggregate's value"
  nil)

(def ^:dynamic *win-slots*
  "window index -> {:idx :type}: where a row holds each window function's value"
  nil)

(def ^:private window-only-names
  #{"row_number" "rank" "dense_rank" "percent_rank" "cume_dist" "ntile" "lag" "lead" "first_value" "last_value" "nth_value"})

(def ^:private aggregate-names
  (into #{"count" "sum" "avg" "min" "max" "bool_and" "bool_or" "every" "string_agg"} #{"array_agg" "json_agg" "jsonb_agg" "json_object_agg" "jsonb_object_agg"}))

(defn- runtime-type
  [{:keys [type]} v]
  (if (= type :dynamic) (types/value-type v) type))

(declare compare-values check-type)

(defn- compare-arrays
  "element by element, nulls after values, then shorter first"
  [a b]
  (or (first (keep (fn [[x y]]
                     (let [c (cond
                               (and (nil? x) (nil? y)) 0
                               (nil? x) 1
                               (nil? y) -1
                               :else (compare-values x y))]
                       (when-not (zero? c) c)))
                   (map vector a b)))
      (compare (count a) (count b))))

(defn- json-rank
  [v]
  (cond (= ::json/null v) 0 (string? v) 1 (number? v) 2 (boolean? v) 3 (vector? v) 4 :else 5))

(defn- compare-json-data
  [a b]
  (let [ra (json-rank a) rb (json-rank b)]
    (cond
      (not= ra rb) (compare ra rb)
      (vector? a) (if (= (count a) (count b)) (compare-arrays a b) (compare (count a) (count b)))
      (map? a) (if (= (count a) (count b))
                 (compare (vec (sort (keys a))) (vec (sort (keys b))))
                 (compare (count a) (count b)))
      (= ::json/null a) 0
      :else (compare a b))))

(defn- compare-values
  [a b]
  (cond
    (and (uuid? a) (uuid? b))
    ;; postgres orders uuids as unsigned bytes
    (let [c (Long/compareUnsigned (.getMostSignificantBits ^UUID a) (.getMostSignificantBits ^UUID b))]
      (if (zero? c)
        (Long/compareUnsigned (.getLeastSignificantBits ^UUID a) (.getLeastSignificantBits ^UUID b))
        c))
    (and (vector? a) (vector? b)) (compare-arrays a b)
    (and (json/json? a) (json/json? b)) (let [x (json/normalize (:data a)) y (json/normalize (:data b))]
                                          (if (= x y) 0 (compare-json-data x y)))
    (and (interval/interval? a) (interval/interval? b)) (compare (interval/compare-key a) (interval/compare-key b))
    :else (compare a b)))

(defn- comparator-for
  "a compare function specialized to a static type, so hot comparisons skip the
  class checks compare-values makes"
  [t]
  (case (types/category t)
    (:numeric :string :bool :datetime) compare
    nil compare-values
    :array compare-arrays
    :interval (fn [a b] (compare (interval/compare-key a) (interval/compare-key b)))
    (if-let [n (types/enum-name t)]
      ;; enums sort by label position
      (let [positions (get-in *plan-db* [:types n :positions])]
        (fn [a b] (compare (get positions a) (get positions b))))
      compare-values)))

(defn- align
  "makes two non-null values comparable. unknown literals take the other side's type"
  [a at b bt op]
  (cond
    ;; char(n) compares without trailing spaces
    (and (or (= at :bpchar) (= bt :bpchar))
         (every? #(or (= % :unknown) (= :string (types/category %))) [at bt]))
    [(str/trimr a) (str/trimr b)]
    (and (= at :unknown) (= bt :unknown)) [a b]
    (and (= at :unknown) (= :string (types/category bt))) [a b]
    (and (= bt :unknown) (= :string (types/category at))) [a b]
    (= at :unknown) [(types/coerce a bt nil) b]
    (= bt :unknown) [a (types/coerce b at nil)]
    (not= (types/category at) (types/category bt))
    (err/throw! "42883" "operator does not exist: %s %s %s" (types/type-name at) (name op) (types/type-name bt))
    (and (= :datetime (types/category at)) (not= (class a) (class b)))
    [(types/coerce a :timestamp nil) (types/coerce b :timestamp nil)]
    :else [a b]))

(def ^:private comparisons
  {:= zero? :<> (complement zero?) :< neg? :> pos? :<= (complement pos?) :>= (complement neg?)})

(defn- sql-and
  [a b]
  (cond (or (false? a) (false? b)) false
        (or (nil? a) (nil? b)) nil
        :else true))

(defn- sql-or
  [a b]
  (cond (or (true? a) (true? b)) true
        (or (nil? a) (nil? b)) nil
        :else false))

(defn- negate
  [v]
  (cond
    (instance? Integer v) (int (- (long v)))
    (instance? Long v) (Math/negateExact (long v))
    (instance? BigDecimal v) (.negate ^BigDecimal v)
    (instance? Double v) (- (double v))
    (instance? Float v) (float (- (double v)))
    (interval/interval? v) (interval/negate v)
    :else (err/throw! "42883" "operator does not exist: - %s" (types/type-name (types/value-type v)))))

(def ^:private int-rank {:int2 0 :int4 1 :int8 2})

(defn- common-type
  "the type postgres resolves several expression types to, e.g. CASE branches or COALESCE args"
  [what ts]
  (let [ts (distinct (remove #{:unknown :dynamic} ts))
        all? (fn [cat] (every? #(= cat (types/category %)) ts))]
    (cond
      (empty? ts) :unknown
      (= 1 (count ts)) (first ts)
      (all? :numeric) (cond
                        (some #{:float4 :float8} ts) :float8
                        (some #{:numeric} ts) :numeric
                        :else (apply max-key int-rank ts))
      (all? :string) :text
      (all? :datetime) (if (some #{:timestamptz} ts) :timestamptz :timestamp)
      :else (err/throw! "42804" "%s types %s and %s cannot be matched"
                        what (types/type-name (first ts)) (types/type-name (second ts))))))

(defn- conform
  "converts a value of type from to type to"
  [v from to]
  (if (or (nil? v) (= from to) (= to :unknown))
    v
    (types/coerce v to nil)))

(defn- division-by-zero
  []
  (err/throw! "22012" "division by zero"))

(defn- nbase-head
  "weight and first digit of a numeric in postgres's base-10000 representation"
  [^BigDecimal d]
  (let [d (.abs d)
        ip (.toBigInteger d)]
    (cond
      (zero? (.signum d)) [0 0]
      (pos? (.signum ip)) (let [s (str ip)
                                n (count s)
                                lead (let [r (rem n 4)] (if (zero? r) 4 r))]
                            [(quot (dec n) 4) (Long/parseLong (subs s 0 lead))])
      :else (let [frac (subs (.toPlainString d) 2)
                  frac (str frac (str/join (repeat (mod (- (count frac)) 4) \0)))
                  groups (map #(Long/parseLong (str/join %)) (partition 4 frac))
                  [i g] (first (keep-indexed (fn [i g] (when (pos? g) [i g])) groups))]
              [(- (inc i)) g]))))

(defn- division-scale
  "postgres select_div_scale: keeps at least 16 significant digits"
  [^BigDecimal a ^BigDecimal b]
  (let [[w1 d1] (nbase-head a)
        [w2 d2] (nbase-head b)
        qweight (cond-> (- w1 w2) (<= d1 d2) dec)]
    (-> (- 16 (* qweight 4)) (max (.scale a) (.scale b) 0) (min 1000))))

(defn- integer-arith
  [o t a b]
  (let [a (long a)
        b (long b)
        r (try
            (case o
              :+ (Math/addExact a b)
              :- (Math/subtractExact a b)
              :* (Math/multiplyExact a b)
              :/ (if (zero? b) (division-by-zero) (quot a b))
              :% (if (zero? b) (division-by-zero) (rem a b)))
            (catch ArithmeticException _
              (err/throw! "22003" "%s out of range" (types/type-name t))))]
    (types/coerce r t nil)))

(defn- numeric-arith
  [o ^BigDecimal a ^BigDecimal b]
  (case o
    :+ (.add a b)
    :- (.subtract a b)
    :* (.multiply a b)
    :/ (if (zero? (.signum b)) (division-by-zero) (.divide a b (int (division-scale a b)) RoundingMode/HALF_UP))
    :% (if (zero? (.signum b)) (division-by-zero) (.remainder a b))))

(defn- float-arith
  [o t a b]
  (let [a (double a)
        b (double b)
        r (case o
            :+ (+ a b)
            :- (- a b)
            :* (* a b)
            :/ (if (zero? b) (division-by-zero) (/ a b))
            :% (err/throw! "42883" "operator does not exist: %s %% %s" (types/type-name t) (types/type-name t)))]
    (if (= t :float4) (float r) r)))

(defn- date-plus-days
  [^java.sql.Date d n]
  (java.sql.Date/valueOf (.plusDays (.toLocalDate d) (long n))))

(defn- timestamp-plus
  [t ts iv]
  (types/coerce (interval/add-to (.toLocalDateTime ^Timestamp (types/coerce ts :timestamp nil)) iv) t nil))

(defn- local-time
  ^java.time.LocalDateTime [v]
  (.toLocalDateTime ^Timestamp (types/coerce v :timestamp nil)))

(defn- interval-arith
  "[f type] for datetime and interval arithmetic, nil when the types don't apply"
  [o lt rt lt0 rt0]
  (let [ts? #{:timestamp :timestamptz}
        iv? #(= % :interval)
        num? #(= :numeric (types/category %))
        iv #(conform %1 %2 :interval)]
    (cond
      (and (ts? lt) (iv? rt) (#{:+ :-} o))
      [(fn [a b] (timestamp-plus lt a (cond-> (iv b rt0) (= o :-) interval/negate))) lt]
      (and (iv? lt) (ts? rt) (= o :+)) [(fn [a b] (timestamp-plus rt b (iv a lt0))) rt]
      (and (= lt :date) (iv? rt) (#{:+ :-} o))
      [(fn [a b] (timestamp-plus :timestamp a (cond-> (iv b rt0) (= o :-) interval/negate))) :timestamp]
      (and (iv? lt) (= rt :date) (= o :+)) [(fn [a b] (timestamp-plus :timestamp b (iv a lt0))) :timestamp]
      (and (iv? lt) (iv? rt) (#{:+ :-} o))
      [(fn [a b] (interval/plus (iv a lt0) (cond-> (iv b rt0) (= o :-) interval/negate))) :interval]
      (and (iv? lt) (num? rt) (= o :*)) [(fn [a b] (interval/times (iv a lt0) b)) :interval]
      (and (num? lt) (iv? rt) (= o :*)) [(fn [a b] (interval/times (iv b rt0) a)) :interval]
      (and (iv? lt) (num? rt) (= o :/))
      [(fn [a b] (if (zero? (double b)) (division-by-zero) (interval/times (iv a lt0) (/ 1M (bigdec b))))) :interval]
      (and (ts? lt) (ts? rt) (= o :-)) [(fn [a b] (interval/between (local-time a) (local-time b))) :interval])))

(defn- arith-fn
  "returns [f result-type] for o applied to operands of type lt and rt"
  [o lt0 rt0]
  (let [datetime? #(= :datetime (types/category %))
        ;; timestamp + 'literal' reads the literal as an interval; minus reads it as a timestamp
        resolve (fn [t other] (cond
                                (not (#{:unknown :dynamic} t)) t
                                (and (= t :unknown) (datetime? other) (= o :+)) :interval
                                :else other))
        lt (resolve lt0 rt0)
        rt (resolve rt0 lt0)
        lc (types/category lt)
        rc (types/category rt)
        no-op #(err/throw! "42883" "operator does not exist: %s %s %s" (types/type-name lt) (name o) (types/type-name rt))]
    (cond
      (#{:unknown :dynamic} lt) (err/throw! "42725" "operator is not unique: unknown %s unknown" (name o))
      (and (= lc :numeric) (= rc :numeric))
      (let [t (common-type "operator" [lt rt])
            op (case t
                 (:int2 :int4 :int8) #(integer-arith o t %1 %2)
                 :numeric #(numeric-arith o %1 %2)
                 #(float-arith o t %1 %2))]
        [(fn [a b] (op (conform a lt0 t) (conform b rt0 t))) t])
      (and (= lt :date) (int-rank rt) (#{:+ :-} o))
      [(fn [a b] (date-plus-days (conform a lt0 :date) (cond-> (long (conform b rt0 rt)) (= o :-) -))) :date]
      (and (int-rank lt) (= rt :date) (= o :+))
      [(fn [a b] (date-plus-days (conform b rt0 :date) (conform a lt0 lt))) :date]
      (and (= lt :date) (= rt :date) (= o :-))
      [(fn [a b] (int (.between java.time.temporal.ChronoUnit/DAYS
                                (.toLocalDate ^java.sql.Date (conform b rt0 :date))
                                (.toLocalDate ^java.sql.Date (conform a lt0 :date)))))
       :int4]
      (interval-arith o lt rt lt0 rt0) (interval-arith o lt rt lt0 rt0)
      (and (= lt :jsonb) (= o :-) (or (= rt0 :unknown) (= :string rc)))
      [(fn [a b] (json/remove-key (conform a lt0 :jsonb) (if (string? b) b (str b)))) :jsonb]
      (and (= lt :jsonb) (= o :-) (int-rank rt))
      [(fn [a b] (json/remove-index (conform a lt0 :jsonb) (long b))) :jsonb]
      (and (= lt :jsonb) (= o :-) (= :string (types/category (types/array-elem rt))))
      [(fn [a b] (reduce #(if (some? %2) (json/remove-key %1 %2) %1) (conform a lt0 :jsonb) b)) :jsonb]
      :else (no-op))))

(defn- like-regex
  [^String pattern ^String escape case-insensitive]
  (let [esc (if (seq escape) (int (.charAt escape 0)) -1)
        n (count pattern)
        sb (StringBuilder.)]
    (loop [i 0]
      (when (< i n)
        (let [c (.charAt pattern i)]
          (cond
            (= (int c) esc) (do (when (= (inc i) n)
                                  (err/throw! "22025" "LIKE pattern must not end with escape character"))
                                (.append sb (Pattern/quote (str (.charAt pattern (inc i)))))
                                (recur (+ i 2)))
            (= c \%) (do (.append sb ".*") (recur (inc i)))
            (= c \_) (do (.append sb ".") (recur (inc i)))
            :else (do (.append sb (Pattern/quote (str c))) (recur (inc i)))))))
    (Pattern/compile (str sb) (if case-insensitive
                                (bit-or Pattern/DOTALL Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE)
                                Pattern/DOTALL))))

(defn- text-of
  "value as postgres text; char(n) drops its padding"
  [v t]
  (if (= t :bpchar) (str/trimr v) (str v)))

(defn- resolve-literal
  "postgres converts unknown literals to the resolved type at plan time, even in branches never taken"
  [ast x t]
  (if (and (= :lit (first ast)) (= :unknown (:type x)) (not= t :unknown))
    (let [v (types/coerce (second ast) t nil)]
      {:f (fn [_ _] v) :type t})
    x))

(declare compile-expr)

(defn- check-arity
  [fname xs n]
  (when-not (= n (count xs))
    (err/throw! "42883" "function %s does not exist" fname)))

(declare index-key)

(defn- array-arg
  [x v]
  (when (some? v)
    (if (string? v) (types/coerce v (types/array-of :text) nil) v)))

(defn- array-length
  [v dim]
  (loop [v v d dim]
    (cond
      (not (vector? v)) nil
      (empty? v) nil
      (= d 1) (int (count v))
      :else (recur (first v) (dec d)))))

(defn- json-scalar
  "sql value as json data, timestamps in iso form"
  [v]
  (cond
    (instance? Timestamp v) (let [s (str (.toLocalDateTime ^Timestamp v))]
                              (if (re-matches #".*T\d{2}:\d{2}" s) (str s ":00") s))
    (instance? java.sql.Date v) (str v)
    (uuid? v) (str v)
    (vector? v) (mapv json-scalar v)
    (interval/interval? v) (interval/text v)
    :else (json/->data v)))

(defn- json-text
  "a sql value as json text, the way the json builders write it"
  [v]
  (cond
    (nil? v) "null"
    (json/json? v) (json/text v)
    (vector? v) (str "[" (str/join "," (map json-text v)) "]")
    :else (json/data->text (json-scalar v))))

(defn- collection-fn
  "array and json functions"
  [fname xs]
  (let [no-fn #(err/throw! "42883" "function %s(%s) does not exist"
                           fname (str/join ", " (map (comp types/type-name :type) xs)))
        arity (fn [& ns] (when-not (some #{(count xs)} ns) (no-fn)))
        fs (mapv :f xs)
        t0 (:type (first xs))
        call (fn [f] (fn [row ctx] (f (mapv #(% row ctx) fs))))]
    (case fname
      "array_length" (do (arity 2)
                         {:f (call (fn [[a d]] (when (and a d) (array-length a (long d))))) :type :int4})
      "cardinality" (do (arity 1)
                        {:f (call (fn [[a]] (when a (int (count (flatten a)))))) :type :int4})
      "array_append" (do (arity 2)
                         {:f (call (fn [[a e]] (conj (or a []) e))) :type t0})
      "array_prepend" (do (arity 2)
                          {:f (call (fn [[e a]] (into [e] a))) :type (:type (second xs))})
      "array_cat" (do (arity 2)
                      {:f (call (fn [[a b]] (when (or a b) (into (or a []) b)))) :type (if (types/array-elem t0) t0 (:type (second xs)))})
      "array_position" (do (arity 2)
                           {:f (call (fn [[a e]]
                                       (when a
                                         (first (keep-indexed (fn [i v] (when (= (index-key v) (index-key e)) (int (inc i)))) a)))))
                            :type :int4})
      "array_remove" (do (arity 2)
                         {:f (call (fn [[a e]] (when a (filterv #(not= (index-key %) (index-key e)) a)))) :type t0})
      "array_to_string" (do (arity 2 3)
                            {:f (call (fn [[a sep null-text]]
                                        (when (and a sep)
                                          (str/join sep (keep #(cond (some? %) (types/text-form %) null-text null-text) (flatten a))))))
                             :type :text})
      "jsonb_build_object" (do (when (odd? (count xs)) (err/throw! "22023" "argument list must have even number of elements"))
                               {:f (call (fn [vs]
                                           (json/from-data
                                            (into {} (map (fn [[k v]]
                                                            (when (nil? k) (err/throw! "22004" "argument 1: key must not be null"))
                                                            [(types/text-form k) (json-scalar v)])
                                                          (partition 2 vs))))))
                                :type :jsonb})
      "jsonb_build_array" {:f (call (fn [vs] (json/from-data (mapv json-scalar vs)))) :type :jsonb}
      "json_build_object" (do (when (odd? (count xs)) (err/throw! "22023" "argument list must have even number of elements"))
                              {:f (call (fn [vs]
                                          (json/json-value
                                           (str "{" (str/join ", " (map (fn [[k v]]
                                                                          (when (nil? k) (err/throw! "22004" "argument 1: key must not be null"))
                                                                          (str (json/data->text (types/text-form k)) " : " (json-text v)))
                                                                        (partition 2 vs)))
                                                "}"))))
                               :type :json})
      "json_build_array" {:f (call (fn [vs] (json/json-value (str "[" (str/join ", " (map json-text vs)) "]")))) :type :json}
      "to_json" (do (arity 1)
                    {:f (call (fn [[v]] (when (some? v) (json/json-value (json-text v))))) :type :json})
      ("json_typeof" "json_array_length" "jsonb_strip_nulls" "json_strip_nulls" "jsonb_pretty")
      (do (arity 1)
          (let [kind (if (str/starts-with? fname "jsonb") :jsonb :json)]
            (when-not (#{kind :unknown :dynamic} t0) (no-fn))
            (case fname
              "json_typeof" {:f (call (fn [[v]] (some-> v (types/coerce :json nil) json/type-of))) :type :text}
              "json_array_length" {:f (call (fn [[v]]
                                              (when v
                                                (let [data (:data (types/coerce v :json nil))]
                                                  (if (vector? data)
                                                    (int (count data))
                                                    (err/throw! "22023" "cannot get array length of a scalar"))))))
                                   :type :int4}
              ("jsonb_strip_nulls" "json_strip_nulls") {:f (call (fn [[v]] (some-> v (types/coerce kind nil) json/strip-nulls))) :type kind}
              "jsonb_pretty" {:f (call (fn [[v]] (some-> v (types/coerce :jsonb nil) json/pretty))) :type :text})))
      ("jsonb_extract_path" "jsonb_extract_path_text" "json_extract_path" "json_extract_path_text")
      (do (when (empty? xs) (no-fn))
          (let [kind (if (str/starts-with? fname "jsonb") :jsonb :json)
                text? (str/ends-with? fname "_text")]
            {:f (call (fn [[v & steps]]
                        (when (and v (not-any? nil? steps))
                          (let [r (json/path (types/coerce v kind nil) (mapv types/text-form steps))]
                            (if text? (json/as-text r) r)))))
             :type (if text? :text kind)}))
      ("jsonb_set" "jsonb_insert")
      (do (arity 3 4)
          (when-not (#{:jsonb :unknown :dynamic} t0) (no-fn))
          {:f (call (fn [[v path new flag]]
                      (when (and v path new)
                        (let [v (types/coerce v :jsonb nil)
                              path (types/coerce path (types/array-of :text) nil)
                              new (types/coerce new :jsonb nil)]
                          (if (= fname "jsonb_set")
                            (json/set-path v path new (if (> (count xs) 3) (true? flag) true))
                            (json/insert-path v path new (true? flag)))))))
           :type :jsonb})
      ("jsonb_exists" "jsonb_exists_any" "jsonb_exists_all")
      (do (arity 2)
          {:f (call (fn [[v k]]
                      (when (and v k)
                        (let [v (types/coerce v :jsonb nil)]
                          (case fname
                            "jsonb_exists" (json/has-key? v k)
                            "jsonb_exists_any" (boolean (some #(and % (json/has-key? v %)) k))
                            "jsonb_exists_all" (every? #(and % (json/has-key? v %)) k))))))
           :type :bool})
      ("array_upper" "array_lower")
      (do (arity 2)
          {:f (call (fn [[a d]]
                      (when (and a d)
                        (when-let [n (array-length a (long d))]
                          (int (if (= fname "array_lower") 1 n))))))
           :type :int4})
      "array_ndims" (do (arity 1)
                        {:f (call (fn [[a]] (when (seq a) (int (loop [x a n 0] (if (vector? x) (recur (first x) (inc n)) n)))))) :type :int4})
      "array_replace" (do (arity 3)
                          {:f (call (fn [[a from to]] (when a (mapv #(if (= (index-key %) (index-key from)) to %) a)))) :type t0})
      "array_positions" (do (arity 2)
                            {:f (call (fn [[a e]]
                                        (when a (vec (keep-indexed (fn [i v] (when (= (index-key v) (index-key e)) (int (inc i)))) a)))))
                             :type (types/array-of :int4)})
      "trim_array" (do (arity 2)
                       {:f (call (fn [[a n]]
                                   (when (and a n)
                                     (when (or (neg? (long n)) (> (long n) (count a)))
                                       (err/throw! "2202E" "number of elements to trim must be between 0 and %d" (count a)))
                                     (subvec a 0 (- (count a) (long n))))))
                        :type t0})
      "to_jsonb" (do (arity 1)
                     {:f (call (fn [[v]] (when (some? v) (json/from-data (json-scalar v))))) :type :jsonb})
      "jsonb_typeof" (do (arity 1)
                         {:f (call (fn [[v]] (some-> v (types/coerce :jsonb nil) json/type-of))) :type :text})
      "jsonb_array_length" (do (arity 1)
                               {:f (call (fn [[v]]
                                           (when v
                                             (let [data (:data (types/coerce v :jsonb nil))]
                                               (if (vector? data)
                                                 (int (count data))
                                                 (err/throw! "22023" "cannot get array length of a non-array"))))))
                                :type :int4})
      (no-fn))))

(defn- find-sequence
  [ctx seq-name]
  (let [n (types/regclass-name seq-name)]
    (or (get-in (:db ctx) [:sequences (names/resolve-name (:db ctx) [:sequences] n)])
        (err/throw! "42P01" "relation \"%s\" does not exist" n))))

(defn next-value
  "advances a sequence. sequence state is shared by every db value, so rollback keeps it"
  [{:keys [state increment min max cycle name]} ctx]
  (let [{:keys [value]} (swap! state (fn [{:keys [value called]}]
                                       (if-not called
                                         {:value value :called true}
                                         (let [nv (try (Math/addExact (long value) (long increment))
                                                       (catch ArithmeticException _ nil))]
                                           (cond
                                             (and nv (<= min nv max)) {:value nv :called true}
                                             cycle {:value (if (pos? increment) min max) :called true}
                                             :else (err/throw! "2200H" "nextval: reached %s value of sequence \"%s\" (%d)"
                                                               (if (pos? increment) "maximum" "minimum") name
                                                               (if (pos? increment) max min)))))))]
    (some-> (:session ctx) (swap! #(-> % (assoc-in [:currval name] value) (assoc :lastval value))))
    value))

(defn- sequence-fn
  "nextval, currval, setval, lastval and pg_get_serial_sequence"
  [fname xs]
  (case fname
    "nextval" (let [_ (check-arity fname xs 1)
                    {f :f} (first xs)]
                {:f (fn [row ctx] (some->> (f row ctx) (find-sequence ctx) (#(next-value % ctx)))) :type :int8})
    "currval" (let [_ (check-arity fname xs 1)
                    {f :f} (first xs)]
                {:f (fn [row ctx]
                      (when-some [n (f row ctx)]
                        (let [{seq-name :name} (find-sequence ctx n)]
                          (or (some-> (:session ctx) deref (get-in [:currval seq-name]))
                              (err/throw! "55000" "currval of sequence \"%s\" is not yet defined in this session" seq-name)))))
                 :type :int8})
    "lastval" (do (check-arity fname xs 0)
                  {:f (fn [_ ctx]
                        (or (some-> (:session ctx) deref :lastval)
                            (err/throw! "55000" "lastval is not yet defined in this session")))
                   :type :int8})
    "setval" (let [[n v called] (map :f xs)]
               (when-not (<= 2 (count xs) 3) (check-arity fname xs 2))
               {:f (fn [row ctx]
                     (let [sq (find-sequence ctx (n row ctx))
                           v (some-> (v row ctx) long)
                           called (if called (called row ctx) true)]
                       (when (some? v)
                         (when-not (<= (:min sq) v (:max sq))
                           (err/throw! "22003" "setval: value %d is out of bounds for sequence \"%s\" (%d..%d)" v (:name sq) (:min sq) (:max sq)))
                         (reset! (:state sq) {:value v :called (boolean called)})
                         (when called
                           (some-> (:session ctx) (swap! assoc-in [:currval (:name sq)] v))))
                       v))
                :type :int8})
    "pg_get_serial_sequence" (let [_ (check-arity fname xs 2)
                                   [t c] (map :f xs)]
                               {:f (fn [row ctx]
                                     (let [tn (types/regclass-name (t row ctx))
                                           table (or (get-in (:db ctx) [:tables (names/resolve-name (:db ctx) [:tables] tn)])
                                                     (err/throw! "42P01" "relation \"%s\" does not exist" tn))
                                           cn (types/regclass-name (c row ctx))
                                           col (or (some #(when (= cn (:name %)) %) (:columns table))
                                                   (err/throw! "42703" "column \"%s\" of relation \"%s\" does not exist" cn tn))]
                                       (:sequence col)))
                                :type :text})
    nil))

(defn- compile-fn
  [scope fname args]
  (let [xs (when (sequential? args) (mapv #(compile-expr scope %) args))]
    (case fname
      ("now" "current_timestamp")
      (do (check-arity fname xs 0)
          {:f (fn [_ ctx] (:now ctx)) :type :timestamptz})

      "current_date"
      {:f (fn [_ ctx] (types/coerce (:now ctx) :date nil)) :type :date}

      "gen_random_uuid"
      (do (check-arity fname xs 0)
          {:f (fn [_ _] (UUID/randomUUID)) :type :uuid})

      "coalesce"
      (let [t (common-type "COALESCE" (map :type xs))
            xs (mapv #(resolve-literal %1 %2 t) args xs)]
        {:f (fn [row ctx]
              (loop [[x & more] xs]
                (when x
                  (let [v ((:f x) row ctx)]
                    (if (some? v)
                      (conform v (:type x) t)
                      (recur more))))))
         :type t})

      ("greatest" "least")
      (let [_ (when (empty? xs) (err/throw! "42601" "syntax error at or near \")\""))
            t (common-type (str/upper-case fname) (map :type xs))
            xs (mapv #(resolve-literal %1 %2 t) args xs)
            cmp (comparator-for t)
            better? (if (= fname "greatest") pos? neg?)]
        {:f (fn [row ctx]
              (reduce (fn [best x]
                        (let [v ((:f x) row ctx)]
                          (if (nil? v)
                            best
                            (let [v (conform v (:type x) t)]
                              (if (or (nil? best) (better? (cmp v best))) v best)))))
                      nil
                      xs))
         :type t})

      "nullif"
      (let [_ (check-arity fname xs 2)
            {af :f t :type} (first xs)
            {eq :f} (compile-expr scope [:cmp := (first args) (second args)])]
        {:f (fn [row ctx]
              (let [a (af row ctx)]
                (when (some? a)
                  (if (true? (eq row ctx)) nil a))))
         :type (if (= t :unknown) :text t)})

      ("lower" "upper")
      (let [_ (check-arity fname xs 1)
            {f :f} (first xs)
            op (if (= fname "lower") str/lower-case str/upper-case)]
        {:f (fn [row ctx] (some-> (f row ctx) str op)) :type :text})

      (or (sequence-fn fname xs) (functions/compile-function fname xs) (collection-fn fname xs)))))

(declare plan-query run-query filtered-rows index-key hashable?)

(defn- per-execution
  "computes a value once per statement execution"
  [ctx k compute]
  (let [^java.util.Map cache (:subquery-cache ctx)]
    (if (.containsKey cache k)
      (.get cache k)
      (let [v (compute)] (.put cache k v) v))))

(defn- plan-subquery
  "plans a subquery inside an expression. :values runs it for the current row;
  an uncorrelated subquery runs once per execution"
  [scope sel]
  (let [flag (volatile! false)
        plan (binding [*outer-scopes* (cons scope *outer-scopes*)
                       *correlated* (cons flag *correlated*)]
               (plan-query *plan-db* sel))
        correlated @flag
        run (fn [row ctx] (run-query (:db ctx) plan (assoc ctx :outer (cons row (:outer ctx)))))]
    {:plan plan
     :correlated correlated
     :values (if correlated
               run
               (fn [row ctx] (per-execution ctx plan #(run row ctx))))}))

(defn- collection-concat
  "|| for arrays and jsonb, nil for text concatenation"
  [lf lt rf rt]
  (let [la (types/array-elem lt)
        ra (types/array-elem rt)]
    (cond
      (or la ra)
      (let [t (or (when la lt) (when ra rt))
            elem (types/array-elem t)]
        {:f (fn [row ctx]
              (let [a (lf row ctx)
                    b (rf row ctx)
                    as-array (fn [v vt] (cond
                                          (nil? v) []
                                          (types/array-elem vt) (types/coerce v t nil)
                                          (and (= vt :unknown) (string? v) (str/starts-with? (str/trim v) "{")) (types/coerce v t nil)
                                          :else [(types/coerce v elem nil)]))]
                (if (and (nil? a) (nil? b))
                  nil
                  (into (as-array a lt) (as-array b rt)))))
         :type t})

      (or (= lt :jsonb) (= rt :jsonb))
      {:f (fn [row ctx]
            (let [a (lf row ctx)
                  b (rf row ctx)]
              (when (and (some? a) (some? b))
                (json/concat-json (types/coerce a :jsonb nil) (types/coerce b :jsonb nil)))))
       :type :jsonb})))

(defn- subquery-type
  [plan]
  (let [t (:type (first (:outs plan)))]
    (if (= t :unknown) :text t)))

(declare compile-expr)

(defn- compile-row-quantified
  "(a, b) op ANY/ALL (select x, y ...), op = or <>: a row matches when every field
  is equal, and differs when any field differs"
  [scope [o [_ xs] sel quantifier]]
  (when-not (#{:= :<>} o)
    (err/unsupported "row comparison %s with a subquery" (name o)))
  (let [{:keys [plan values]} (plan-subquery scope sel)
        n (count xs)]
    (when (not= n (count (:outs plan)))
      (err/throw! "42601" (if (< n (count (:outs plan))) "subquery has too many columns" "subquery has too few columns")))
    (let [fs (mapv #(:f (compile-expr scope %)) xs)
          tests (vec (map-indexed (fn [i x]
                                    (:f (compile-expr [] [:cmp o [:ref {:idx 0 :type (:type (compile-expr scope x))}]
                                                          [:ref {:idx 1 :type (:type (nth (:outs plan) i))}]])))
                                  xs))
          combine (if (= o :=) sql-and sql-or)
          any? (= quantifier :any)]
      {:f (fn [row ctx]
            (let [vs (mapv #(% row ctx) fs)]
              (reduce (fn [acc sv]
                        (let [r (reduce combine (map-indexed (fn [i v] ((tests i) [v (nth sv i)] ctx)) vs))]
                          (if any?
                            (if (true? r) (reduced true) (sql-or acc r))
                            (if (false? r) (reduced false) (sql-and acc r)))))
                      (not any?)
                      (values row ctx))))
       :type :bool})))

(defn compile-expr
  [scope e]
  (let [[op & args] e]
    (case op
      :lit (let [[v t] args] {:f (fn [_ _] v) :type t})

      :param (let [[i] args] {:f (fn [_ ctx] (get (:params ctx) i)) :type (get *param-types* i :dynamic)})

      :col (let [[qualifier col-name] args
                 col (resolve-column scope qualifier col-name)]
             (if-let [depth (:outer col)]
               (let [e (:entry col)
                     g (entry-fn e)]
                 (run! #(vreset! % true) (take (inc depth) *correlated*))
                 {:f (fn [_ ctx] (g (nth (:outer ctx) depth) ctx)) :type (:type e) :column e})
               {:f (entry-fn col) :type (:type col) :column col}))

      :ref (let [col (first args)]
             {:f (entry-fn col) :type (:type col) :column col})

      :default (err/throw! "42601" "DEFAULT is not allowed in this context")

      :not (let [{f :f} (compile-expr scope (first args))]
             {:f (fn [row ctx] (let [v (f row ctx)] (when (some? v) (not v)))) :type :bool})

      (:and :or) (let [[l r] (map #(:f (compile-expr scope %)) args)
                       combine (if (= op :and) sql-and sql-or)]
                   {:f (fn [row ctx] (combine (l row ctx) (r row ctx))) :type :bool})

      :cmp (let [[o l r] args
                 lx (compile-expr scope l)
                 rx (compile-expr scope r)
                 test (comparisons o)
                 [lt rt] [(:type lx) (:type rx)]]
             ;; postgres rejects mismatched operand types at plan time, even with no rows
             (when (and (not-any? #{:dynamic :unknown} [lt rt])
                        (or (not= (types/category lt) (types/category rt))
                            (and (types/array-elem lt) (types/array-elem rt)
                                 (not= (types/category (types/array-elem lt)) (types/category (types/array-elem rt))))))
               (err/throw! "42883" "operator does not exist: %s %s %s" (types/type-name lt) (name o) (types/type-name rt)))
             (when (some #{:json} [lt rt])
               (err/throw! "42883" "operator does not exist: %s %s %s" (types/type-name lt) (name o) (types/type-name rt)))
             (let [lf (:f lx)
                   rf (:f rx)
                   ;; both types known and directly comparable: skip per-row alignment
                   direct? (and (not-any? #{:dynamic :unknown :bpchar} [lt rt])
                                (or (not= :datetime (types/category lt)) (= lt rt)))]
               {:f (if direct?
                     (let [cmp (comparator-for lt)]
                       (fn [row ctx]
                         (let [a (lf row ctx)
                               b (rf row ctx)]
                           (when (and (some? a) (some? b))
                             (test (cmp a b))))))
                     ;; an enum compared to a literal still orders by label position
                     (let [cmp (if-let [et (some #(when (types/enum-name %) %) [lt rt])] (comparator-for et) compare-values)]
                       (fn [row ctx]
                         (let [a (lf row ctx)
                               b (rf row ctx)]
                           (when (and (some? a) (some? b))
                             (let [[a b] (align a (runtime-type lx a) b (runtime-type rx b) o)]
                               (test (cmp a b))))))))
                :type :bool}))

      :is-null (let [[x negated] args
                     {f :f} (compile-expr scope x)]
                 {:f (fn [row ctx] (let [n (nil? (f row ctx))] (if negated (not n) n))) :type :bool})

      :cast (let [[x {:keys [type args]}] args
                  type (resolve-type *plan-db* type)
                  {f :f} (compile-expr scope x)]
              (let [from (:type (compile-expr scope x))
                    ;; timestamptz text carries the session offset
                    f (if (and (= from :timestamptz) (= :string (types/category type)))
                        (fn [row ctx] (some-> (f row ctx) types/timestamptz-text))
                        f)]
                {:f (fn [row ctx] (types/coerce (f row ctx) type args)) :type (check-type *plan-db* type)}))

      :neg (let [x (compile-expr scope (first args))]
             {:f (fn [row ctx] (some-> ((:f x) row ctx) negate)) :type (:type x)})

      :fn (let [[fname fargs flag _ filter] args]
            ;; built-ins live in pg_catalog; another schema must exist to be told the function doesn't
            (some->> (names/schema-of fname) (names/check-schema *plan-db*))
            (cond
              (aggregate-names fname) (err/throw! "42803" "aggregate functions are not allowed in this context")
              (window-only-names fname) (err/throw! "42809" "window function %s requires an OVER clause" fname)
              filter (err/throw! "42809" "FILTER specified, but %s is not an aggregate function" fname)
              (= flag :distinct) (err/throw! "42809" "DISTINCT specified, but %s is not an aggregate function" fname)
              :else (compile-fn scope fname fargs)))

      :agg (let [{:keys [idx type]} (get *agg-slots* (first args))]
             {:f (fn [row _] (nth row idx)) :type type})

      :win (let [{:keys [idx type]} (get *win-slots* (first args))]
             {:f (fn [row _] (nth row idx)) :type type})

      :window (err/throw! "42P20" "window functions are not allowed in this context")

      :arith (let [[o l r] args
                   {lf :f lt :type} (compile-expr scope l)
                   {rf :f rt :type} (compile-expr scope r)
                   [op t] (arith-fn o lt rt)]
               {:f (fn [row ctx]
                     (let [a (lf row ctx)
                           b (rf row ctx)]
                       (when (and (some? a) (some? b))
                         (op a b))))
                :type t})

      :concat (let [[l r] args
                    {lf :f lt :type} (compile-expr scope l)
                    {rf :f rt :type} (compile-expr scope r)
                    text? #(or (#{:unknown :dynamic} %) (= :string (types/category %)))]
                (if-let [x (or (when (= :tsvector lt rt)
                                 {:f (fn [row ctx]
                                       (let [a (lf row ctx) b (rf row ctx)]
                                         (when (and (some? a) (some? b)) (ts/concat-vectors a b))))
                                  :type :tsvector})
                               (collection-concat lf lt rf rt))]
                  x
                  (do
                    (when-not (or (text? lt) (text? rt))
                      (err/throw! "42883" "operator does not exist: %s || %s" (types/type-name lt) (types/type-name rt)))
                    {:f (fn [row ctx]
                          (let [a (lf row ctx)
                                b (rf row ctx)]
                            (when (and (some? a) (some? b))
                              (str (text-of a lt) (text-of b rt)))))
                     :type :text})))

      :like (let [[x p {:keys [case-insensitive negated escape similar]}] args
                  {xf :f xt :type} (compile-expr scope x)
                  {pf :f pt :type} (compile-expr scope p)
                  cache (atom {})
                  regex (fn [pattern]
                          (or (get @cache pattern)
                              (let [re (if similar
                                         (functions/similar-pattern pattern escape)
                                         (like-regex pattern escape case-insensitive))]
                                (when (> (count @cache) 256) (reset! cache {}))
                                (swap! cache assoc pattern re)
                                re)))]
              (doseq [t [xt pt]]
                (when-not (or (#{:unknown :dynamic} t) (= :string (types/category t)))
                  (err/throw! "42883" "operator does not exist: %s %s %s"
                              (types/type-name xt) (if case-insensitive "~~*" "~~") (types/type-name pt))))
              {:f (fn [row ctx]
                    (let [v (xf row ctx)
                          pattern (pf row ctx)]
                      (when (and (some? v) (some? pattern))
                        (let [m (.matches (.matcher ^Pattern (regex pattern) (str v)))]
                          (if negated (not m) m)))))
               :type :bool})

      :regex (let [[x p {:keys [case-insensitive negated]}] args
                   {xf :f} (compile-expr scope x)
                   {pf :f} (compile-expr scope p)
                   cache (java.util.concurrent.ConcurrentHashMap.)
                   compile-re (fn [^String pattern]
                                (or (.get cache pattern)
                                    (let [re (try (Pattern/compile pattern (if case-insensitive (bit-or Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE) 0))
                                                  (catch java.util.regex.PatternSyntaxException e
                                                    (err/throw! "2201B" "invalid regular expression: %s" (.getDescription e))))]
                                      (when (> (.size cache) 256) (.clear cache))
                                      (.put cache pattern re)
                                      re)))]
               {:f (fn [row ctx]
                     (let [v (xf row ctx)
                           pattern (pf row ctx)]
                       (when (and (some? v) (some? pattern))
                         (let [m (.find (.matcher ^Pattern (compile-re pattern) (types/text-form v)))]
                           (if negated (not m) m)))))
                :type :bool})

      :distinct-from (let [[l r negated] args
                           {lf :f} (compile-expr scope l)
                           {rf :f} (compile-expr scope r)
                           {eq :f} (compile-expr scope [:cmp := l r])]
                       {:f (fn [row ctx]
                             (let [a (lf row ctx)
                                   b (rf row ctx)
                                   distinct (cond
                                              (and (nil? a) (nil? b)) false
                                              (or (nil? a) (nil? b)) true
                                              :else (not (eq row ctx)))]
                               (if negated (not distinct) distinct)))
                        :type :bool})

      :is-bool (let [[x want negated] args
                     {f :f t :type} (compile-expr scope x)]
                 (when-not (#{:bool :unknown :dynamic} t)
                   (err/throw! "42804" "argument of IS %s must be type boolean, not type %s" (if want "TRUE" "FALSE") (types/type-name t)))
                 {:f (fn [row ctx] (let [hit (= want (f row ctx))] (if negated (not hit) hit))) :type :bool})

      :bit (let [[o & xs] args
                 cs (mapv #(compile-expr scope %) xs)
                 ts (map :type cs)
                 _ (doseq [t ts]
                     (when-not (#{:int2 :int4 :int8 :dynamic} t)
                       (err/throw! "42883" "operator does not exist: %s" (str/join (str " " (name o) " ") (map types/type-name ts)))))
                 t (if (#{:shl :shr :not} o) (first ts) (if (some #{:int8} ts) :int8 (if (some #{:int4 :dynamic} ts) :int4 :int2)))
                 out #(case t :int8 (long %) :int2 (short %) (int %))
                 [af bf] (map :f cs)]
             {:f (if (= o :not)
                   (fn [row ctx] (some-> (af row ctx) long bit-not out))
                   (let [op (case o :and bit-and :or bit-or :xor bit-xor :shl bit-shift-left :shr bit-shift-right)]
                     (fn [row ctx]
                       (let [a (af row ctx) b (bf row ctx)]
                         (when (and (some? a) (some? b))
                           (out (op (long a) (long b))))))))
              :type t})

      :in (let [[x vals negated] args
                test (reduce (fn [acc v] [:or acc [:cmp := x v]]) [:cmp := x (first vals)] (rest vals))]
            (compile-expr scope (if negated [:not test] test)))

      :case (let [[switch whens else-expr] args
                  conds (mapv (fn [[w _]] (:f (compile-expr scope (if switch [:cmp := switch w] w)))) whens)
                  thens (mapv (fn [[_ th]] (compile-expr scope th)) whens)
                  else-x (some->> else-expr (compile-expr scope))
                  branches (cond-> thens else-x (conj else-x))
                  t (common-type "CASE" (map :type branches))
                  thens (mapv (fn [[_ th] x] (resolve-literal th x t)) whens thens)
                  else-x (when else-x (resolve-literal else-expr else-x t))
                  pick (fn [row ctx]
                         (loop [i 0]
                           (cond
                             (= i (count conds)) else-x
                             (true? ((nth conds i) row ctx)) (nth thens i)
                             :else (recur (inc i)))))]
              {:f (fn [row ctx]
                    (when-let [x (pick row ctx)]
                      (conform ((:f x) row ctx) (:type x) t)))
               :type t})

      :subquery (let [{:keys [plan values]} (plan-subquery scope (first args))
                      _ (when (not= 1 (count (:outs plan)))
                          (err/throw! "42601" "subquery must return only one column"))]
                  {:f (fn [row ctx]
                        (let [rows (values row ctx)]
                          (when (> (count rows) 1)
                            (err/throw! "21000" "more than one row returned by a subquery used as an expression"))
                          (first (first rows))))
                   :type (subquery-type plan)})

      :exists (let [{:keys [plan values correlated]} (plan-subquery scope (first args))]
                (if (and correlated (not (:set-op plan)) (not (:grouped plan)) (nil? (:limit plan)) (nil? (:offset plan)))
                  ;; only whether a row passes WHERE matters, so skip outputs
                  {:f (fn [row ctx]
                        (boolean (seq (filtered-rows (:db ctx) plan (assoc ctx :outer (cons row (:outer ctx)))))))
                   :type :bool}
                  {:f (fn [row ctx] (boolean (seq (values row ctx)))) :type :bool}))

      :quantified (if (= :row (first (second args)))
                    (compile-row-quantified scope args)
                    (let [[o x sel quantifier] args
                          {:keys [plan values correlated]} (plan-subquery scope sel)
                          _ (when (not= 1 (count (:outs plan)))
                              (err/throw! "42601" "subquery has too many columns"))
                          {xf :f xt :type} (compile-expr scope x)
                          st (subquery-type plan)
                        ;; compares an [x value] pair with the usual operator rules
                          test (:f (compile-expr [] [:cmp o [:ref {:idx 0 :type xt}] [:ref {:idx 1 :type st}]]))
                          any? (= quantifier :any)]
                      (if (and any? (= o :=) (not correlated) (hashable? xt st))
                      ;; uncorrelated IN probes a hash set built once per execution
                        (let [set-key (Object.)]
                          {:f (fn [row ctx]
                                (let [{:keys [ks has-null]} (per-execution ctx set-key
                                                                           #(let [vs (map first (values row ctx))]
                                                                              {:ks (set (map index-key (remove nil? vs)))
                                                                               :has-null (boolean (some nil? vs))
                                                                               :empty (empty? vs)}))
                                      v (xf row ctx)]
                                  (cond
                                    (and (empty? ks) (not has-null)) false
                                    (nil? v) nil
                                    (contains? ks (index-key v)) true
                                    has-null nil
                                    :else false)))
                           :type :bool})
                        {:f (fn [row ctx]
                              (let [v (xf row ctx)]
                                (reduce (fn [acc [sv]]
                                          (let [r (test [v sv] ctx)]
                                            (if any?
                                              (if (true? r) (reduced true) (sql-or acc r))
                                              (if (false? r) (reduced false) (sql-and acc r)))))
                                        (not any?)
                                        (values row ctx))))
                         :type :bool})))

      :array (let [xs (mapv #(compile-expr scope %) (first args))
                   t (common-type "ARRAY" (map :type xs))
                   t (if (#{:unknown :dynamic} t) :text t)
                   xs (mapv #(resolve-literal %1 %2 t) (first args) xs)]
               {:f (fn [row ctx] (mapv #(conform ((:f %) row ctx) (:type %) t) xs))
                ;; nested ARRAY[[...]] keeps the element's array type
                :type (if (types/array-elem t) t (types/array-of t))})

      :subscript (let [;; a[i][j] indexes one multi-dimensional array
                       [base idxs] (loop [x e idxs ()]
                                     (if (= :subscript (first x))
                                       (recur (second x) (cons (nth x 2) idxs))
                                       [x (vec idxs)]))
                       {xf :f xt :type} (compile-expr scope base)
                       nfs (mapv #(:f (compile-expr scope %)) idxs)]
                   (when (= xt :json)
                     (err/throw! "42804" "cannot subscript type json because it does not support subscripting"))
                   (if (= xt :jsonb)
                     ;; jsonb subscripts read like -> chains
                     (compile-expr scope (reduce (fn [acc k] [:json-op "->" acc k]) base idxs))
                     (do (when-not (or (types/array-elem xt) (#{:dynamic :unknown} xt))
                           (err/throw! "42804" "cannot subscript type %s because it does not support subscripting" (types/type-name xt)))
                         {:f (fn [row ctx]
                               (reduce (fn [v nf]
                                         (let [n (nf row ctx)]
                                           (if (and (vector? v) (some? n) (<= 1 (long n) (count v)))
                                             (nth v (dec (long n)))
                                             (reduced nil))))
                                       (xf row ctx)
                                       nfs))
                          :type (or (types/array-elem xt) :dynamic)})))

      :slice (let [[x lo hi] args
                   {xf :f xt :type} (compile-expr scope x)
                   lof (some->> lo (compile-expr scope) :f)
                   hif (some->> hi (compile-expr scope) :f)]
               (when-not (or (types/array-elem xt) (#{:dynamic :unknown} xt))
                 (err/throw! "42804" "cannot subscript type %s because it does not support subscripting" (types/type-name xt)))
               {:f (fn [row ctx]
                     (let [a (xf row ctx)
                           l (if lof (lof row ctx) 1)
                           h (if hif (hif row ctx) Integer/MAX_VALUE)]
                       (when (and a (some? l) (some? h))
                         (let [from (max 1 (long l))
                               to (min (count a) (long h))]
                           (if (> from to) [] (subvec a (dec from) to))))))
                :type (if (#{:dynamic :unknown} xt) :dynamic xt)})

      :json-exists (let [[x k mode] args
                         {xf :f xt :type} (compile-expr scope x)
                         {kf :f kt :type} (compile-expr scope k)
                         op ({:one "?" :any "?|" :all "?&"} mode)]
                     (when-not (#{:jsonb :unknown :dynamic} xt)
                       (err/throw! "42883" "operator does not exist: %s %s %s" (types/type-name xt) op (types/type-name kt)))
                     {:f (fn [row ctx]
                           (let [v (xf row ctx)
                                 key (kf row ctx)]
                             (when (and (some? v) (some? key))
                               (let [v (types/coerce v :jsonb nil)]
                                 (case mode
                                   :one (json/has-key? v (str key))
                                   :any (boolean (some #(and (some? %) (json/has-key? v %)) (types/coerce key (types/array-of :text) nil)))
                                   :all (every? #(and (some? %) (json/has-key? v %)) (types/coerce key (types/array-of :text) nil)))))))
                      :type :bool})

      :hash-minus (let [[x p xor-form] args
                        {xf :f xt :type} (compile-expr scope x)]
                    (if (= xt :jsonb)
                      (let [{pf :f} (compile-expr scope p)]
                        {:f (fn [row ctx]
                              (let [v (xf row ctx) path (pf row ctx)]
                                (when (and (some? v) (some? path))
                                  (json/delete-path v (types/coerce path (types/array-of :text) nil)))))
                         :type :jsonb})
                      (compile-expr scope xor-form)))

      :quantified-array (let [[o x arr quantifier] args
                              {xf :f xt :type} (compile-expr scope x)
                              {af :f at :type} (compile-expr scope arr)
                              elem (cond
                                     (types/array-elem at) (types/array-elem at)
                                     (#{:unknown :dynamic} at) :dynamic
                                     :else (err/throw! "42809" "op ANY/ALL (array) requires array on right side"))
                              array-type (types/array-of (if (#{:unknown :dynamic} xt) :text xt))
                              test (:f (compile-expr [] [:cmp o [:ref {:idx 0 :type xt}] [:ref {:idx 1 :type elem}]]))
                              any? (= quantifier :any)]
                          {:f (fn [row ctx]
                                (let [v (xf row ctx)
                                      a (af row ctx)
                                      a (if (string? a) (types/coerce a array-type nil) a)]
                                  (when (some? a)
                                    (reduce (fn [acc item]
                                              (let [r (test [v item] ctx)]
                                                (if any?
                                                  (if (true? r) (reduced true) (sql-or acc r))
                                                  (if (false? r) (reduced false) (sql-and acc r)))))
                                            (not any?)
                                            (flatten a)))))
                           :type :bool})

      :json-op (let [[o x k] args
                     {xf :f xt :type} (compile-expr scope x)
                     {kf :f kt :type} (compile-expr scope k)
                     _ (when-not (#{:json :jsonb :dynamic :unknown} xt)
                         (err/throw! "42883" "operator does not exist: %s %s %s" (types/type-name xt) o (types/type-name kt)))
                     kind (if (= xt :json) :json :jsonb)
                     text? (#{"->>" "#>>"} o)
                     path? (#{"#>" "#>>"} o)]
                 {:f (fn [row ctx]
                       (let [v (xf row ctx)
                             key (kf row ctx)]
                         (when (and (some? v) (some? key))
                           (let [v (types/coerce v kind nil)
                                 r (if path?
                                     (json/path v (types/coerce key (types/array-of :text) nil))
                                     (json/field v (if (string? key) key (long key))))]
                             (if text? (json/as-text r) r)))))
                  :type (if text? :text kind)})

      :contains (let [[l r] args
                      {lf :f lt :type} (compile-expr scope l)
                      {rf :f rt :type} (compile-expr scope r)
                      t (first (remove #{:unknown :dynamic} [lt rt]))
                      t (if (= :json (types/category t)) :jsonb t)]
                  (when-not (or (nil? t) (types/array-elem t) (= t :jsonb))
                    (err/throw! "42883" "operator does not exist: %s @> %s" (types/type-name lt) (types/type-name rt)))
                  {:f (fn [row ctx]
                        (let [a (lf row ctx)
                              b (rf row ctx)]
                          (when (and (some? a) (some? b))
                            (let [t (or t (types/value-type a))
                                  a (types/coerce a t nil)
                                  b (types/coerce b t nil)]
                              (if (json/json? a)
                                (json/contains-json? a b)
                                (let [ks (set (map index-key (remove nil? (flatten a))))]
                                  (every? #(and (some? %) (contains? ks (index-key %))) (flatten b))))))))
                   :type :bool})

      :overlap (let [[l r] args
                     {lf :f lt :type} (compile-expr scope l)
                     {rf :f rt :type} (compile-expr scope r)
                     t (first (remove #{:unknown :dynamic} [lt rt]))]
                 (when-not (or (nil? t) (types/array-elem t))
                   (err/throw! "42883" "operator does not exist: %s && %s" (types/type-name lt) (types/type-name rt)))
                 {:f (fn [row ctx]
                       (let [a (lf row ctx)
                             b (rf row ctx)]
                         (when (and (some? a) (some? b))
                           (let [t (or t (types/value-type a))
                                 ks (set (map index-key (remove nil? (flatten (types/coerce a t nil)))))]
                             (boolean (some #(and (some? %) (contains? ks (index-key %))) (flatten (types/coerce b t nil))))))))
                  :type :bool})

      (err/unsupported "expression %s" (pr-str e)))))

(defn- label-for
  [[op & args]]
  (case op
    :col (second args)
    :ref (:name (first args))
    ;; operators written as functions, such as ^, have no name
    :fn (if (re-find #"^[a-z_]" (first args)) (first args) "?column?")
    :window (:fn (first args))
    :case "case"
    :exists "exists"
    :array "array"
    (:subscript :slice) (label-for (first args))
    :subquery (let [{:keys [kind expr alias]} (first (:items (first args)))]
                (if (= kind :expr) (or alias (label-for expr)) "?column?"))
    :cast (let [inner (label-for (first args))
                ;; a cast of a cast of a literal is named for the outer type, as postgres does
                typed? (fn typed? [x] (and (vector? x) (= :cast (first x))
                                           (or (= "?column?" (label-for (second x))) (typed? (second x)))))]
            (if (or (= "?column?" inner) (typed? (first args)))
              (let [t (:type (second args))] (:name (types/type-info (or (types/array-elem t) t))))
              inner))
    "?column?"))

(defn- expand-items
  "select items as {:label :expr}, with * expanded to column references.
  star is what an unqualified * covers, which differs from scope when JOIN USING merges columns"
  [scope star items]
  (vec
   (mapcat
    (fn [{:keys [kind table expr alias]}]
      (case kind
        :all (let [cols (if table (filter #(and (= table (:source %)) (not (:merged %))) scope) star)]
               (when (and table (empty? cols))
                 (err/throw! "42P01" "missing FROM-clause entry for table \"%s\"" table))
               (when (empty? scope)
                 (err/throw! "42601" "SELECT * with no tables specified is not valid"))
               (map (fn [col] {:label (:name col) :expr [:ref col]}) cols))
        :expr [{:label (or alias (label-for expr)) :expr expr}]))
    items)))

(defn- compile-outputs
  "{:label :table :type :f} per output column, where :f reads an input row"
  [scope expanded]
  (mapv (fn [{:keys [label expr]}]
          (let [x (compile-expr scope expr)]
            {:label label :table (get-in x [:column :table]) :type (:type x) :f (:f x)}))
        expanded))

(defn- output-columns
  [scope items]
  (compile-outputs scope (expand-items scope scope items)))

(defn- result-type
  [t values]
  (case t
    :dynamic (if-let [v (first values)] (types/value-type v) :text)
    :unknown :text
    t))

(defn- output-values
  [outs rows ctx]
  (mapv (fn [row] (mapv #((:f %) row ctx) outs)) rows))

(defn- result-set*
  [outs data]
  {:columns (vec (map-indexed (fn [i {:keys [label table type]}]
                                {:label label :table (some-> table names/bare) :type (result-type type (keep #(nth % i) data))})
                              outs))
   :rows data})

(defn- result-set
  [outs rows ctx]
  (result-set* outs (output-values outs rows ctx)))

;; create / drop

(defn- unique-constraints
  [table-key columns constraints]
  (let [table-name (names/bare table-key)
        pks (concat (for [c columns :when (:primary-key c)] {:columns [(:name c)] :name (:pk-name c)})
                    (filter #(= :primary-key (:type %)) constraints))]
    (when (> (count pks) 1)
      (err/throw! "42P16" "multiple primary keys for table \"%s\" are not allowed" table-name))
    (concat
     (for [{cols :columns n :name} pks]
       {:columns cols :primary true :name (or n (str table-name "_pkey"))})
     (for [c columns :when (:unique c)]
       {:columns [(:name c)] :name (or (:unique-name c) (str table-name "_" (:name c) "_key"))})
     (for [{cols :columns n :name t :type} constraints :when (= :unique t)]
       {:columns cols :name (or n (str table-name "_" (str/join "_" cols) "_key"))}))))

(declare full-unique? index-rows)

(defn- foreign-keys
  "resolves REFERENCES clauses against the referenced table's unique constraints"
  [db table-name columns col-index uniques constraints]
  (let [specs (concat (for [c columns r (:references c)] (assoc r :columns [(:name c)]))
                      (filter #(= :foreign-key (:type %)) constraints))
        missing #(err/throw! "42703" "column \"%s\" referenced in foreign key constraint does not exist" %)]
    (mapv (fn [{fk-cols :columns :keys [ref-table ref-columns on-delete on-update name]}]
            (let [ref (if (= ref-table table-name)
                        {:columns columns :col-index col-index :uniques uniques}
                        (find-table db ref-table))
                  ref-cols (or ref-columns
                               (some #(when (:primary %) (:columns %)) (:uniques ref))
                               (err/throw! "42830" "there is no primary key for referenced table \"%s\"" ref-table))
                  fk-name (or name (str (names/bare table-name) "_" (str/join "_" fk-cols) "_fkey"))]
              (doseq [c fk-cols] (when-not (col-index c) (missing c)))
              (doseq [c ref-cols] (when-not (get (:col-index ref) c) (missing c)))
              (when (not= (count fk-cols) (count ref-cols))
                (err/throw! "42830" "number of referencing and referenced columns for foreign key disagree"))
              (when-not (some #(and (or (nil? (:idxs %)) (full-unique? %)) (:columns %) (= (set ref-cols) (set (:columns %)))) (:uniques ref))
                (err/throw! "42830" "there is no unique constraint matching given keys for referenced table \"%s\"" ref-table))
              (doseq [[c rc] (map vector fk-cols ref-cols)]
                (when (not= (types/category (:type (nth columns (col-index c))))
                            (types/category (:type (nth (:columns ref) (get (:col-index ref) rc)))))
                  (err/throw! "42804" "foreign key constraint \"%s\" cannot be implemented" fk-name)))
              {:name fk-name
               :columns fk-cols
               :idxs (mapv col-index fk-cols)
               :ref-table ref-table
               :ref-columns ref-cols
               :ref-idxs (mapv (:col-index ref) ref-cols)
               :on-delete on-delete
               :on-update on-update}))
          specs)))

(declare contains-subquery?)

(defn- check-constraints
  [table-name columns constraints]
  (let [scope (table-scope {:name table-name :columns columns} table-name)]
    (vec (for [{:keys [expr name col]} (concat (for [c columns k (:checks c)] (assoc k :col (:name c)))
                                               (filter #(= :check (:type %)) constraints))]
           (let [first-col (or col (some #(when (and (vector? %) (= :col (first %))) (nth % 2))
                                         (tree-seq vector? seq expr)))]
             (when (contains-subquery? expr)
               (err/throw! "0A000" "cannot use subquery in check constraint"))
             {:name (or name (str (names/bare table-name) "_" (when first-col (str first-col "_")) "check"))
              :expr expr
              :f (:f (compile-expr scope expr))})))))

(defn- type-bounds
  [type-name]
  (case (some-> type-name str/lower-case)
    ("smallint" "int2") [-32768 32767]
    ("integer" "int" "int4") [-2147483648 2147483647]
    ("bigint" "int8" nil) [Long/MIN_VALUE Long/MAX_VALUE]
    (err/throw! "22023" "sequence type must be smallint, integer, or bigint")))

(defn- make-sequence
  "a sequence definition; base is the definition ALTER SEQUENCE starts from"
  ([seq-name opts owned-by] (make-sequence seq-name opts owned-by nil))
  ([seq-name opts owned-by base]
   (let [type-name (get opts :type (:type-name base))
         [tmin tmax] (type-bounds type-name)
         increment (get opts :increment (:increment base 1))
         _ (when (zero? increment) (err/throw! "22023" "INCREMENT must not be zero"))
         pick (fn [k dflt] (if (contains? opts k) (or (get opts k) dflt) (get base k dflt)))
         min (pick :min (if (pos? increment) 1 tmin))
         max (pick :max (if (pos? increment) tmax -1))
         start (get opts :start (:start base (if (pos? increment) min max)))
         restart (:restart opts)]
     (when (< max min)
       (err/throw! "22023" "MINVALUE (%d) must be less than MAXVALUE (%d)" min max))
     (when (< start min)
       (err/throw! "22023" "START value (%d) cannot be less than MINVALUE (%d)" start min))
     (when (> start max)
       (err/throw! "22023" "START value (%d) cannot be greater than MAXVALUE (%d)" start max))
     {:name seq-name
      :type-name type-name
      :increment increment
      :min min
      :max max
      :start start
      :cycle (get opts :cycle (:cycle base false))
      :owned-by (or owned-by (:owned-by base))
      ;; RESTART is transactional because it replaces the state in the db value
      :state (if (or (nil? base) restart)
               (atom {:value (if (and restart (not= :start restart)) restart start) :called false})
               (:state base))})))

(defn- create-sequence
  [db {seq-name :name :keys [if-not-exists options]}]
  (cond
    (and if-not-exists (get-in db [:sequences seq-name])) {:db db :update-count 0}
    (or (get-in db [:sequences seq-name]) (get-in db [:tables seq-name]))
    (err/throw! "42P07" "relation \"%s\" already exists" seq-name)
    :else {:db (assoc-in db [:sequences seq-name] (make-sequence seq-name options nil)) :update-count 0}))

(defn- alter-sequence
  [db {seq-name :name :keys [if-exists options]}]
  (if-let [base (get-in db [:sequences seq-name])]
    {:db (assoc-in db [:sequences seq-name] (make-sequence seq-name options nil base)) :update-count 0}
    (if if-exists
      {:db db :update-count 0}
      (err/throw! "42P01" "relation \"%s\" does not exist" seq-name))))

(defn- default-sequences
  "sequences a column default reads through nextval('name')"
  [col]
  (set (for [node (tree-seq vector? seq (:default col))
             :when (and (vector? node) (= :fn (first node)) (= "nextval" (second node)))
             :let [arg (first (nth node 2))
                   arg (if (= :cast (first arg)) (second arg) arg)]
             :when (= :lit (first arg))]
         (types/regclass-name (second arg)))))

(defn- uses-sequence?
  "whether column c draws from one of the sequences in dropped"
  [db dropped c]
  (or (dropped (:sequence c))
      (some #(dropped (names/resolve-name db [:sequences] %)) (default-sequences c))))

(defn- drop-sequence
  [db {:keys [names if-exists cascade]}]
  (when-let [missing (and (not if-exists) (first (remove #(get-in db [:sequences %]) names)))]
    (err/throw! "42P01" "sequence \"%s\" does not exist" missing))
  (let [dropped (set names)
        uses (fn [c] (uses-sequence? db dropped c))
        users (for [[_ t] (:tables db) c (:columns t) :when (uses c)] c)]
    (when (and (seq users) (not cascade))
      (err/throw! "2BP01" "cannot drop sequence %s because other objects depend on it" (uses (first users))))
    ;; CASCADE drops the column defaults that use the sequence
    {:db (-> db
             (update :sequences #(apply dissoc % names))
             (update :tables update-vals
                     (fn [t] (update t :columns (fn [cols] (mapv #(cond-> % (uses %) (dissoc :sequence :default)) cols))))))
     :update-count 0}))

(defn- schema-key
  "plans are cached by schema, so equal schemas in different dbs share them"
  [table columns uniques]
  [table columns (mapv (juxt :name :columns) uniques)])

(defn- relation-exists?
  [db rel-name]
  (or (get-in db [:tables rel-name])
      (get-in db [:views rel-name])
      (get-in db [:sequences rel-name])
      (get-in db [:indexes rel-name])
      (let [schema (names/schema-of rel-name)
            n (names/bare rel-name)]
        (some (fn [[tn t]] (and (= schema (names/schema-of tn)) (some #(#{rel-name n} (:name %)) (:uniques t)))) (:tables db)))))

(defn- index-name
  "postgres's default index name, made unique with a number"
  [db table elements]
  (let [base (str table "_" (str/join "_" (map #(or (:column %) "expr") elements)) "_idx")]
    (first (remove #(relation-exists? db %) (cons base (map #(str base %) (iterate inc 1)))))))

(defn- unique-from-index
  "the unique constraint a CREATE UNIQUE INDEX definition enforces on t"
  [t {idx-name :name :keys [elements where]}]
  (let [scope (table-scope t (:name t))
        plain (every? :column elements)]
    (doseq [{c :column} elements]
      (when (and c (not (get (:col-index t) c)))
        (err/throw! "42703" "column \"%s\" does not exist" c)))
    (cond-> {:name idx-name :index {} :index-only true}
      plain (assoc :columns (mapv :column elements) :idxs (mapv #(get (:col-index t) (:column %)) elements))
      (not plain) (assoc :key-fn (let [fs (mapv #(:f (compile-expr scope (or (:expr %) [:col nil (:column %)]))) elements)]
                                   (fn [row] (mapv #(% row {}) fs))))
      where (assoc :pred (:f (compile-expr scope where))))))

(defn- index-all
  "builds a unique constraint's index over every row"
  [u rows]
  (try (first (index-rows [(assoc u :index {})] rows 0))
       (catch java.sql.SQLException e
         (if (= "23505" (.getSQLState e))
           (err/throw! "23505" "could not create unique index \"%s\"" (:name u))
           (throw e)))))

(defn- create-index
  [db {idx-name :name :keys [table unique if-not-exists elements where] :as stmt}]
  (let [t (find-table db table)]
    (cond
      (and idx-name if-not-exists (relation-exists? db idx-name))
      {:db db :update-count 0}

      (and idx-name (relation-exists? db idx-name))
      (err/throw! "42P07" "relation \"%s\" already exists" idx-name)

      :else
      (let [idx-name (or idx-name (index-name db table elements))
            _ (when (some contains-subquery? (cons where (keep :expr elements)))
                (err/throw! "0A000" "cannot use subquery in index predicate"))
            idx-def (assoc (dissoc stmt :op :if-not-exists) :name idx-name)
            u (unique-from-index t idx-def)
            db (assoc-in db [:indexes idx-name] idx-def)]
        (if-not unique
          {:db db :update-count 0}
          (let [uniques (conj (:uniques t) (index-all u (:rows t)))]
            {:db (update-in db [:tables table] assoc :uniques uniques :schema-key (schema-key table (:columns t) uniques))
             :update-count 0}))))))

(defn- drop-index
  [db {:keys [names if-exists]}]
  (doseq [n names]
    (when-not (get-in db [:indexes n])
      (if-let [t (some (fn [[_ t]] (when (some #(= n (:name %)) (:uniques t)) t)) (:tables db))]
        (err/throw! "2BP01" "cannot drop index %s because constraint %s on table %s requires it" n n (:name t))
        (when-not if-exists
          (err/throw! "42704" "index \"%s\" does not exist" n)))))
  {:db (reduce (fn [db n]
                 (if-let [{:keys [table]} (get-in db [:indexes n])]
                   (-> db
                       (update :indexes dissoc n)
                       (update-in [:tables table]
                                  (fn [t]
                                    (let [uniques (filterv #(not= n (:name %)) (:uniques t))]
                                      (assoc t :uniques uniques :schema-key (schema-key (:name t) (:columns t) uniques))))))
                   db))
               db
               names)
   :update-count 0})

(defn- check-type
  "fails unless an enum type, or the element of an enum array, exists in db"
  [db t]
  (when-let [n (types/enum-name (or (types/array-elem t) t))]
    (when-not (get-in db [:types n])
      (err/throw! "42704" "type \"%s\" does not exist" n)))
  t)

(defn- enum-def
  [labels]
  {:labels labels :positions (zipmap labels (range))})

(defn- create-type
  [db {type-name :name :keys [labels]}]
  (when (or (get-in db [:types type-name]) (types/type-names (names/bare type-name)))
    (err/throw! "42710" "type \"%s\" already exists" type-name))
  (when-let [dup (first (for [[l c] (frequencies labels) :when (> c 1)] l))]
    (err/throw! "23505" "duplicate key value violates unique constraint \"pg_enum_typid_label_index\"" dup))
  {:db (assoc-in db [:types type-name] (enum-def labels)) :update-count 0})

(defn- alter-type
  [db {type-name :name :keys [label if-not-exists position neighbor]}]
  (let [{:keys [labels positions]} (or (get-in db [:types type-name])
                                       (err/throw! "42704" "type \"%s\" does not exist" type-name))]
    (cond
      (contains? positions label)
      (if if-not-exists
        {:db db :update-count 0}
        (err/throw! "42710" "enum label \"%s\" already exists" label))

      (and neighbor (not (contains? positions neighbor)))
      (err/throw! "22023" "\"%s\" is not an existing enum label" neighbor)

      :else
      (let [at (case position
                 :before (positions neighbor)
                 :after (inc (positions neighbor))
                 (count labels))]
        {:db (assoc-in db [:types type-name] (enum-def (vec (concat (take at labels) [label] (drop at labels)))))
         :update-count 0}))))

(declare drop-column)

(defn- drop-type
  [db {:keys [names if-exists cascade]}]
  (doseq [n names]
    (when-not (or if-exists (get-in db [:types n]))
      (err/throw! "42704" "type \"%s\" does not exist" n)))
  (let [dropped (set names)
        users (for [[_ t] (:tables db) c (:columns t)
                    :when (dropped (types/enum-name (or (types/array-elem (:type c)) (:type c))))]
                c)]
    (when (and (seq users) (not cascade))
      (err/throw! "2BP01" "cannot drop type %s because other objects depend on it" (first (filter #(get-in db [:types %]) names))))
    ;; CASCADE drops the columns of the type
    (let [db (reduce (fn [db [tn cn]] (drop-column db (find-table db tn) {:column cn :cascade true}))
                     db
                     (for [[tn t] (:tables db) c (:columns t)
                           :when (dropped (types/enum-name (or (types/array-elem (:type c)) (:type c))))]
                       [tn (:name c)]))]
      {:db (update db :types #(apply dissoc % names)) :update-count 0})))

(defn- create-table
  [db {:keys [table if-not-exists columns constraints]}]
  (if (or (get-in db [:tables table]) (get-in db [:views table]))
    (if if-not-exists
      {:db db :update-count 0}
      (err/throw! "42P07" "relation \"%s\" already exists" table))
    (let [_ (when-let [dup (first (for [[n c] (frequencies (map :name columns)) :when (> c 1)] n))]
              (err/throw! "42701" "column \"%s\" specified more than once" dup))
          _ (doseq [c columns] (check-type db (:type c)))
          col-index (zipmap (map :name columns) (range))
          uniques (vec (unique-constraints table columns constraints))
          _ (doseq [u uniques c (:columns u)]
              (when-not (col-index c)
                (err/throw! "42703" "column \"%s\" named in key does not exist" c)))
          ;; each unique constraint keeps an index of normalized key -> row position
          uniques (mapv #(assoc % :idxs (mapv col-index (:columns %)) :index {}) uniques)
          pk-cols (set (mapcat :columns (filter :primary uniques)))
          owned (for [c columns :when (or (:serial c) (:identity c))]
                  (let [base (str table "_" (:name c) "_seq")
                        seq-name (first (remove #(or (get-in db [:sequences %]) (get-in db [:tables %]))
                                                (cons base (map #(str base %) (iterate inc 1)))))]
                    [(:name c) (make-sequence seq-name {:type (if (= :int2 (:type c)) "smallint" (if (= :int4 (:type c)) "integer" "bigint"))}
                                              [table (:name c)])]))
          seq-of (into {} (map (fn [[c sq]] [c (:name sq)]) owned))
          columns (mapv (fn [c]
                          (cond-> c
                            (pk-cols (:name c)) (assoc :not-null true)
                            (seq-of (:name c)) (assoc :sequence (seq-of (:name c)))))
                        columns)
          db (reduce (fn [db [_ sq]] (assoc-in db [:sequences (:name sq)] sq)) db owned)]
      {:db (assoc-in db [:tables table]
                     {:name table
                      :columns columns
                      :col-index col-index
                      :rows []
                      :uniques uniques
                      :fks (foreign-keys db table columns col-index uniques constraints)
                      :checks (check-constraints table columns constraints)
                      ;; plans are cached by schema, so equal schemas in different dbs share them
                      :schema-key (schema-key table columns uniques)})
       :update-count 0})))

(defn- dependent-views
  "views that read any of names, directly or through other views"
  [db names]
  (loop [found #{} frontier (set names)]
    (let [more (set (for [[vn v] (:views db) :when (and (not (found vn)) (some frontier (:depends v)))] vn))]
      (if (empty? more) found (recur (into found more) more)))))

(defn- drop-dependent-views
  [db names cascade]
  (let [views (remove (set names) (dependent-views db names))]
    (when (and (seq views) (not cascade))
      (err/throw! "2BP01" "cannot drop %s because other objects depend on it" (first names)))
    (update db :views #(apply dissoc % views))))

(defn- drop-table
  [db {:keys [tables if-exists cascade]}]
  (when-let [v (first (filter #(get-in db [:views %]) tables))]
    (err/throw! "42809" "\"%s\" is not a table" v))
  (when-let [missing (and (not if-exists) (first (remove #(get-in db [:tables %]) tables)))]
    (err/throw! "42P01" "table \"%s\" does not exist" missing))
  (let [db (drop-dependent-views db (filter #(get-in db [:tables %]) tables) cascade)
        dropped (set tables)
        referenced (set (for [[n t] (:tables db) :when (not (dropped n)) fk (:fks t) :when (dropped (:ref-table fk))]
                          (:ref-table fk)))]
    (when (and (seq referenced) (not cascade))
      (err/throw! "2BP01" "cannot drop table %s because other objects depend on it" (first (filter referenced tables))))
    ;; CASCADE drops the referencing constraints, not the referencing tables
    {:db (-> db
             (update :tables (fn [ts]
                               (update-vals (apply dissoc ts tables)
                                            (fn [t] (update t :fks (fn [fks] (filterv #(not (dropped (:ref-table %))) fks)))))))
             ;; serial sequences and indexes belong to their table
             (update :sequences (fn [sqs] (into {} (remove #(dropped (first (:owned-by (val %))))) sqs)))
             (update :indexes (fn [ixs] (into {} (remove #(dropped (:table (val %)))) ixs))))
     :update-count 0}))

;; plans

(def ^:private ^java.util.concurrent.ConcurrentHashMap plan-cache (java.util.concurrent.ConcurrentHashMap.))

(declare cached-plan*)

(defn- cached-plan
  "plans depend only on the statement and table schemas, never on data"
  [k ctx build]
  (let [k (conj k names/*search-path*)
        k (if-let [ts (not-empty (:types (:db ctx)))] (conj k ts) k)]
    (cached-plan* k ctx build)))

(defn- cached-plan*
  [k ctx build]
  (or (.get plan-cache k)
      (let [plan (binding [*param-types* (:param-types ctx)] (build))]
        (when (> (.size plan-cache) 10000)
          (.clear plan-cache))
        (.putIfAbsent plan-cache k plan)
        plan)))

;; indexes

(defn- index-key
  "normalizes a value so keys that are equal under postgres = are equal clojure values"
  [v]
  (cond
    (instance? BigDecimal v) (let [s (.stripTrailingZeros ^BigDecimal v)]
                               (if (<= (.scale s) 0)
                                 (try (.longValueExact s) (catch ArithmeticException _ s))
                                 s))
    (or (instance? Integer v) (instance? Long v) (instance? Short v)) (long v)
    (or (instance? Double v) (instance? Float v)) (if (Double/isFinite (double v))
                                                    (index-key (BigDecimal/valueOf (double v)))
                                                    v)
    (vector? v) (mapv index-key v)
    (json/json? v) [::json (json/normalize (:data v))]
    (interval/interval? v) [::interval (interval/compare-key v)]
    :else v))

(defn- unique-key
  "normalized key of row under unique constraint u, nil when the row can't conflict:
  a deleted row, a null key column, or a row outside a partial index"
  [{:keys [idxs key-fn pred]} row]
  (when (and row (or (nil? pred) (true? (pred row {}))))
    (let [vs (if key-fn (key-fn row) (mapv #(nth row %) idxs))]
      (when-not (some nil? vs)
        (mapv index-key vs)))))

(defn- full-unique?
  "a unique constraint on plain columns covering every row, usable for lookups and references"
  [u]
  (and (:idxs u) (not (:pred u))))

(defn- index-rows
  "adds rows starting at position start to every unique index, enforcing uniqueness"
  [uniques rows start]
  (mapv (fn [{:keys [name index] :as u}]
          (assoc u :index
                 (persistent!
                  (reduce (fn [m [pos row]]
                            (if-some [k (unique-key u row)]
                              (if (some? (get m k))
                                (err/throw! "23505" "duplicate key value violates unique constraint \"%s\"" name)
                                (assoc! m k pos))
                              m))
                          (transient index)
                          (map vector (iterate inc start) rows)))))
        uniques))

(defn- conjuncts
  [e]
  (if (= :and (first e)) (mapcat conjuncts (rest e)) [e]))

(defn- index-access
  "finds a unique index whose columns are all pinned by col = constant in the where clause"
  [table scope where]
  (when (and table where)
    (let [eqs (into {} (for [[op o l r] (conjuncts where)
                             :when (and (= op :cmp) (= o :=))
                             [c other] [[l r] [r l]]
                             :let [col (when (= :col (first c)) (local-column scope (nth c 1) (nth c 2)))]
                             :when (and col
                                        (or (#{:lit :param} (first other))
                                            (and (= :col (first other)) (nil? (local-column scope (nth other 1) (nth other 2))))))]
                         [(:idx col) (compile-expr scope other)]))
          col-type #(:type (nth (:columns table) %))
          usable? (fn [{:keys [idxs] :as u}]
                    (and (full-unique? u)
                         (every? eqs idxs)
                         ;; padded chars and floats don't compare by clojure equality
                         (not-any? #(#{:bpchar :float4 :float8} (col-type %)) idxs)))
          pos (first (keep-indexed (fn [i u] (when (usable? u) i)) (:uniques table)))]
      (when pos
        {:unique pos
         :lookups (mapv (fn [idx] {:x (eqs idx) :type (col-type idx)})
                        (:idxs (nth (:uniques table) pos)))}))))

(defn- lookup-key
  "index key for a lookup value, ::none when nothing can match, ::scan when the index can't answer"
  [{:keys [x type]} ctx]
  (let [v ((:f x) [] ctx)
        vt (runtime-type x v)]
    (cond
      (nil? v) ::none
      (= vt :unknown) (index-key (types/coerce v type nil))
      (not= (types/category vt) (types/category type)) ::scan
      (and (= :datetime (types/category type)) (not= vt type)) ::scan
      :else (index-key v))))

(defn- index-positions
  "row positions found through the index, or nil when the table must be scanned"
  [table access ctx]
  (when-let [{:keys [unique lookups]} access]
    (let [ks (mapv #(lookup-key % ctx) lookups)]
      (cond
        (some #{::scan} ks) nil
        (some #{::none} ks) []
        :else (if-some [pos (get (:index (nth (:uniques table) unique)) ks)] [pos] [])))))

;; deleted rows leave nil in :rows so index positions stay valid

(defn- candidate-rows
  "rows matching pred, read through the index when possible, in one eager pass"
  [table access pred ctx]
  (let [rows (:rows table)]
    (into []
          (cond-> (remove nil?) pred (comp (filter #(true? (pred % ctx)))))
          (if-some [positions (index-positions table access ctx)]
            (map #(nth rows %) positions)
            rows))))

(defn- matching-positions
  [table access pred ctx]
  (let [rows (:rows table)
        positions (or (index-positions table access ctx)
                      (filter #(some? (nth rows %)) (range (count rows))))]
    (filterv #(or (nil? pred) (true? (pred (nth rows %) ctx))) positions)))

(defn- unindex-rows
  [uniques rows]
  (mapv (fn [{:keys [index] :as u}]
          (assoc u :index
                 (persistent!
                  (reduce (fn [m row]
                            (if-some [k (unique-key u row)] (dissoc! m k) m))
                          (transient index)
                          rows))))
        uniques))

;; insert

(defn- assign
  "evaluates x against row and stores it in col, applying postgres assignment rules"
  [col x ctx row]
  (let [v ((:f x) row ctx)]
    (when (some? v)
      (let [src (runtime-type x v)]
        (when-not (types/assignable? src (:type col))
          (err/throw! "42804" "column \"%s\" is of type %s but expression is of type %s"
                      (:name col) (types/type-name (:type col)) (types/type-name src)))
        (types/coerce v (:type col) (:args col))))))

(defn- return-keys-items
  "pgjdbc appends RETURNING * (or the requested columns) when generated keys are asked for"
  [return-keys]
  (cond
    (true? return-keys) [{:kind :all}]
    (seq return-keys) (mapv (fn [n] {:kind :expr :expr [:col nil n]}) return-keys)))

(declare plan-query run-query schemas shift-entries with-ctes plan-join absorb-where push-down from-rows)

(defn- arbiters
  "positions of the unique constraints ON CONFLICT checks"
  [t {:keys [target]}]
  (let [uniques (:uniques t)
        hits (fn [pred] (vec (keep-indexed (fn [i u] (when (pred u) i)) uniques)))]
    (cond
      (nil? target) (hits any?)
      (:constraint target) (let [found (hits #(= (:constraint target) (:name %)))]
                             (if (seq found)
                               found
                               (err/throw! "42704" "constraint \"%s\" for table \"%s\" does not exist"
                                           (:constraint target) (:name t))))
      :else (let [_ (doseq [c (:columns target)]
                      (when-not (get (:col-index t) c)
                        (err/throw! "42703" "column \"%s\" does not exist" c)))
                  ;; a WHERE in the target infers partial unique indexes on the same columns
                  found (hits #(and (:idxs %)
                                    (or (not (:pred %)) (:where target))
                                    (= (set (:columns target)) (set (:columns %)))))]
              (if (seq found)
                found
                (err/throw! "42P10" "there is no unique or exclusion constraint matching the ON CONFLICT specification"))))))

(defn- plan-conflict
  [t source on-conflict]
  (when on-conflict
    (let [cols (:columns t)
          ;; DO UPDATE expressions see the existing row followed by the proposed row as excluded
          scope (into (table-scope t source) (shift-entries (table-scope t "excluded") (count cols)))
          sets (:sets on-conflict)]
      (when-let [dup (first (for [[n c] (frequencies (map first sets)) :when (> c 1)] n))]
        (err/throw! "42601" "multiple assignments to same column \"%s\"" dup))
      {:arbiters (arbiters t on-conflict)
       :action (:action on-conflict)
       :assignments (mapv (fn [[col-name e]]
                            (let [idx (or (get (:col-index t) col-name)
                                          (err/throw! "42703" "column \"%s\" of relation \"%s\" does not exist" col-name (:name t)))]
                              (if (= e [:default])
                                [idx :default]
                                (do (when (= :always (:identity (nth cols idx)))
                                      (err/throw! "428C9" "column \"%s\" can only be updated to DEFAULT" col-name))
                                    [idx (compile-expr scope e)]))))
                          sets)
       :pred (some->> (:where on-conflict) (compile-expr scope) :f)})))

(defn- plan-insert
  [db t {:keys [table alias columns rows select returning on-conflict]} return-keys]
  (when-let [dup (first (for [[n c] (frequencies columns) :when (> c 1)] n))]
    (err/throw! "42701" "column \"%s\" specified more than once" dup))
  (let [cols (:columns t)
        targets (if columns
                  (mapv (fn [n] (or (get (:col-index t) n)
                                    (err/throw! "42703" "column \"%s\" of relation \"%s\" does not exist" n table)))
                        columns)
                  (vec (range (count cols))))
        items (or returning (return-keys-items return-keys))
        select-plan (when select (plan-query db select))
        ;; INSERT ... SELECT reads each output column as a typed slot of the selected row
        rows (if select-plan
               [(vec (map-indexed (fn [i o] [:slot i (:type o)]) (:outs select-plan)))]
               rows)]
    {:select select-plan
     :rows (mapv (fn [exprs]
                   (when (> (count exprs) (count targets))
                     (err/throw! "42601" "INSERT has more expressions than target columns"))
                   (when (and columns (< (count exprs) (count targets)))
                     (err/throw! "42601" "INSERT has more target columns than expressions"))
                   (let [provided (zipmap targets exprs)]
                     (mapv (fn [idx col]
                             (let [e (get provided idx)]
                               (if (or (nil? e) (= e [:default]))
                                 :default
                                 (do (when (= :always (:identity col))
                                       (err/throw! "428C9" "cannot insert a non-DEFAULT value into column \"%s\"" (:name col)))
                                     (if (= :slot (first e))
                                       (let [[_ i t] e] {:f (fn [row _] (nth row i)) :type t})
                                       (compile-expr [] e))))))
                           (range)
                           cols)))
                 rows)
     :defaults (mapv #(some->> (:default %) (compile-expr [])) cols)
     :conflict (plan-conflict t (or alias (names/bare table)) on-conflict)
     :outs (when items (output-columns (table-scope t (or alias (names/bare table))) items))}))

(defn- default-value
  [col dflt ctx]
  (cond
    (:sequence col) (types/coerce (next-value (get-in ctx [:db :sequences (:sequence col)]) ctx) (:type col) nil)
    dflt (assign col dflt ctx [])
    :else nil))

(defn- check-not-null
  [table col v]
  (when (and (nil? v) (:not-null col))
    (err/throw! "23502" "null value in column \"%s\" of relation \"%s\" violates not-null constraint"
                (:name col) (:name table)))
  v)

(defn- check-row
  [table row ctx]
  (doseq [{:keys [name f]} (:checks table)]
    (when (false? (f row ctx))
      (err/throw! "23514" "new row for relation \"%s\" violates check constraint \"%s\"" (:name table) name)))
  row)

(defn- build-row
  [table planned defaults ctx source-row]
  ;; every value, sequence defaults included, is computed before constraints are checked
  (let [row (mapv (fn [col x dflt]
                    (if (= x :default)
                      (default-value col dflt ctx)
                      (assign col x ctx source-row)))
                  (:columns table)
                  planned
                  defaults)]
    (dorun (map #(check-not-null table %1 %2) (:columns table) row))
    (check-row table row ctx)))

(defn- conflicting-position
  "position of an existing row that collides with row on one of the arbiter constraints"
  [uniques arbiters row]
  (some (fn [i]
          (let [u (nth uniques i)]
            (some->> (unique-key u row) (get (:index u)))))
        arbiters))

(defn- upsert
  "inserts rows one at a time, resolving arbiter conflicts by skipping or updating the existing row"
  [t {:keys [arbiters action assignments pred]} defaults new-rows ctx]
  (let [cols (:columns t)]
    (loop [rows (:rows t) uniques (:uniques t) written [] replaced [] touched #{} [row & more :as pending] new-rows]
      (if (empty? pending)
        [(assoc t :rows rows :uniques uniques) written replaced]
        (let [pos (conflicting-position uniques arbiters row)
              existing (some->> pos (nth rows))]
          (cond
            (nil? pos)
            (let [at (count rows)]
              (recur (conj rows row) (index-rows uniques [row] at) (conj written row) replaced (conj touched at) more))

            (= action :nothing)
            (recur rows uniques written replaced touched more)

            (touched pos)
            (err/throw! "21000" "ON CONFLICT DO UPDATE command cannot affect row a second time")

            :else
            (let [combined (into existing row)]
              (if (and pred (not (true? (pred combined ctx))))
                (recur rows uniques written replaced touched more)
                (let [updated (reduce (fn [r [idx x]]
                                        (let [col (nth cols idx)]
                                          (assoc r idx (check-not-null t col (if (= x :default)
                                                                               (default-value col (nth defaults idx) ctx)
                                                                               (assign col x ctx combined))))))
                                      existing
                                      assignments)
                      updated (check-row t updated ctx)
                      at (count rows)]
                  (recur (conj (assoc rows pos nil) updated)
                         (-> uniques (unindex-rows [existing]) (index-rows [updated] at))
                         (conj written updated)
                         (conj replaced existing)
                         (conj touched at)
                         more))))))))))

(defn- insert
  [db stmt ctx]
  (let [t (find-table db (:table stmt))
        return-keys (:return-keys ctx)
        plan (cached-plan [(:orig stmt stmt) (schemas db stmt) return-keys (:param-types ctx)] ctx
                          #(with-ctes db stmt (fn [] (plan-insert db t stmt return-keys))))
        new-rows (if-let [select-plan (:select plan)]
                   (let [planned (first (:rows plan))]
                     (mapv #(build-row t planned (:defaults plan) ctx %) (run-query db select-plan ctx)))
                   (mapv #(build-row t % (:defaults plan) ctx []) (:rows plan)))
        [t written replaced] (if-let [conflict (:conflict plan)]
                               (upsert t conflict (:defaults plan) new-rows ctx)
                               [(assoc t
                                       :rows (into (:rows t) new-rows)
                                       :uniques (index-rows (:uniques t) new-rows (count (:rows t))))
                                new-rows
                                []])]
    {:db (assoc-in db [:tables (:table stmt)] t)
     :changes [{:table (:table stmt) :op (if (seq replaced) :update :insert) :removed replaced :added written}]
     :update-count (count written)
     :result-set (when-let [outs (:outs plan)]
                   (result-set outs written ctx))}))

;; update / delete / truncate

(defn- plan-target
  "how UPDATE and DELETE find their rows: through an index or scan of the table, or
  with FROM / USING through a join whose first source is the table, its rows tagged
  with their positions"
  [db t {:keys [table alias joins where]}]
  (let [source (or alias (names/bare table))]
    (if (empty? joins)
      (let [scope (table-scope t source)]
        {:scope scope
         :star scope
         :pred (when where (:f (compile-expr scope where)))
         :access (index-access t scope where)})
      (let [width (count (:columns t))
            pk (some #(when (:primary %) (:idxs %)) (:uniques t))
            entries (mapv #(assoc % :pk pk) (table-scope t source))
            from-plan (reduce #(plan-join db %1 %2)
                              {:scope entries :star entries :width (inc width) :aliases #{source} :joins []
                               :sources [{:kind :tagged :table table :width (inc width) :offset 0 :local entries}]}
                              joins)
            scope (:scope from-plan)
            _ (when where (compile-expr scope where))
            [from-plan where] (absorb-where from-plan where)
            [from-plan where] (push-down from-plan where)]
        {:scope scope
         :star (:star from-plan)
         :from from-plan
         :width width
         :pred (when where (:f (compile-expr scope where)))}))))

(defn- target-matches
  "[position row-for-expressions] per matched row, each table row at most once"
  [db t {:keys [from pred access width]} ctx]
  (if from
    (let [seen (java.util.HashSet.)]
      (into []
            (comp (filter #(or (nil? pred) (true? (pred % ctx))))
                  (keep (fn [row] (let [pos (nth row width)] (when (.add seen pos) [pos row])))))
            (from-rows db from ctx)))
    (mapv (fn [pos] [pos (nth (:rows t) pos)]) (matching-positions t access pred ctx))))

(defn- plan-update
  [db t {:keys [table sets returning] :as stmt} return-keys]
  (when-let [dup (first (for [[n c] (frequencies (map first sets)) :when (> c 1)] n))]
    (err/throw! "42601" "multiple assignments to same column \"%s\"" dup))
  (let [{:keys [scope star] :as target} (plan-target db t stmt)
        cols (:columns t)
        items (or returning (return-keys-items return-keys))]
    {:target target
     :assignments (mapv (fn [[col-name e]]
                          (let [idx (or (get (:col-index t) col-name)
                                        (err/throw! "42703" "column \"%s\" of relation \"%s\" does not exist" col-name table))
                                col (nth cols idx)]
                            (cond
                              (= e [:default]) [idx :default]
                              (= :always (:identity col)) (err/throw! "428C9" "column \"%s\" can only be updated to DEFAULT" col-name)
                              :else [idx (compile-expr scope e)])))
                        sets)
     :defaults (mapv #(some->> (:default %) (compile-expr [])) cols)
     :outs (when items (compile-outputs scope (expand-items scope star items)))}))

(defn- update-rows
  [db stmt ctx]
  (let [t (find-table db (:table stmt))
        return-keys (:return-keys ctx)
        {:keys [target assignments defaults outs]}
        (cached-plan [(:orig stmt stmt) (schemas db stmt) return-keys (:param-types ctx)] ctx
                     #(with-ctes db stmt (fn [] (plan-update db t stmt return-keys))))
        rows (:rows t)
        cols (:columns t)
        matches (target-matches db t target ctx)
        positions (mapv first matches)
        old-rows (mapv #(nth rows %) positions)
        ;; every SET expression sees the old row, so SET a = b, b = a swaps
        new-rows (mapv (fn [[_ erow] old]
                         (check-row t
                                    (reduce (fn [r [idx x]]
                                              (let [col (nth cols idx)]
                                                (assoc r idx (check-not-null t col (if (= x :default)
                                                                                     (default-value col (nth defaults idx) ctx)
                                                                                     (assign col x ctx erow))))))
                                            old
                                            assignments)
                                    ctx))
                       matches
                       old-rows)
        ;; like postgres, the new row versions go to the end of the heap
        start (count rows)
        uniques (-> (:uniques t) (unindex-rows old-rows) (index-rows new-rows start))]
    {:db (assoc-in db [:tables (:table stmt)]
                   (assoc t
                          :rows (into (reduce #(assoc %1 %2 nil) rows positions) new-rows)
                          :uniques uniques))
     :changes [{:table (:table stmt) :op :update :removed old-rows :added new-rows}]
     :update-count (count positions)
     :result-set (when outs
                   (result-set outs
                               (if (:from target)
                                 ;; RETURNING sees the new row followed by the FROM columns
                                 (mapv (fn [[pos erow] new] (-> new (conj pos) (into (subvec erow (inc (count cols))))))
                                       matches new-rows)
                                 new-rows)
                               ctx))}))

(defn- plan-delete
  [db t {:keys [returning] :as stmt} return-keys]
  (let [{:keys [scope star] :as target} (plan-target db t stmt)
        items (or returning (return-keys-items return-keys))]
    {:target target
     :outs (when items (compile-outputs scope (expand-items scope star items)))}))

(defn- delete-rows
  [db stmt ctx]
  (let [t (find-table db (:table stmt))
        return-keys (:return-keys ctx)
        {:keys [target outs]}
        (cached-plan [(:orig stmt stmt) (schemas db stmt) return-keys (:param-types ctx)] ctx
                     #(with-ctes db stmt (fn [] (plan-delete db t stmt return-keys))))
        matches (target-matches db t target ctx)
        positions (mapv first matches)
        old-rows (mapv #(nth (:rows t) %) positions)]
    {:db (assoc-in db [:tables (:table stmt)]
                   (-> t
                       (assoc :rows (reduce #(assoc %1 %2 nil) (:rows t) positions))
                       (update :uniques unindex-rows old-rows)))
     :changes [{:table (:table stmt) :op :delete :removed old-rows}]
     :update-count (count positions)
     :result-set (when outs (result-set outs (if (:from target) (mapv second matches) old-rows) ctx))}))

(declare truncate-tables)

(defn- referencing-tables
  [db names]
  (set (for [[n t] (:tables db) fk (:fks t) :when (contains? names (:ref-table fk))] n)))

(defn- truncate
  [db {:keys [tables restart-identity cascade]}]
  (doseq [n tables] (find-table db n))
  (let [named (set tables)
        ;; CASCADE also empties every table that references one being emptied
        all (if cascade
              (loop [ns named]
                (let [more (into ns (referencing-tables db ns))]
                  (if (= more ns) ns (recur more))))
              named)]
    (when (seq (remove all (referencing-tables db all)))
      (err/throw! "0A000" "cannot truncate a table referenced in a foreign key constraint"))
    (truncate-tables db (vec (concat tables (remove named all))) restart-identity)))

(defn- truncate-tables
  [db tables restart-identity]
  {:db (reduce (fn [db n]
                 (let [t (get-in db [:tables n])
                       db (assoc-in db [:tables n] (-> t
                                                       (assoc :rows [])
                                                       (update :uniques (fn [us] (mapv #(assoc % :index {}) us)))))]
                   (if restart-identity
                     ;; fresh state in the db value keeps the restart transactional
                     (reduce (fn [db seq-name]
                               (update-in db [:sequences seq-name]
                                          #(when % (assoc % :state (atom {:value (:start %) :called false})))))
                             db
                             (keep :sequence (:columns t)))
                     db)))
               db
               tables)
   :update-count 0})

;; foreign keys

(defn- row-key
  "normalized key of a row's columns at idxs, nil when any is null"
  [row idxs]
  (let [vs (mapv #(nth row %) idxs)]
    (when-not (some nil? vs) (mapv index-key vs))))

(defn- key-present?
  "whether table holds a row whose columns (in the given order) equal k"
  [table columns k]
  (let [u (first (filter #(and (full-unique? %) (= (set columns) (set (:columns %)))) (:uniques table)))
        order (mapv #(.indexOf ^java.util.List columns %) (:columns u))]
    (some? (get (:index u) (mapv #(nth k %) order)))))

(defn- set-columns
  "child rows with the foreign key columns set to null or their defaults"
  [child fk action old ctx]
  (let [cols (:columns child)]
    (mapv (fn [row]
            (check-row child
                       (reduce (fn [r idx]
                                 (let [col (nth cols idx)]
                                   (assoc r idx (check-not-null child col
                                                                (when (= action :set-default)
                                                                  (default-value col (some->> (:default col) (compile-expr [])) ctx))))))
                               row
                               (:idxs fk))
                       ctx))
          old)))

(defn- apply-action
  "carries out one foreign key's action for parent keys that disappeared.
  returns [db follow-up-changes rewritten-rows]"
  [db table op [child-name fk] gone moved ctx]
  (let [child (get-in db [:tables child-name])
        rows (:rows child)
        hits (filterv #(when-let [r (nth rows %)] (contains? gone (row-key r (:idxs fk))))
                      (range (count rows)))
        old (mapv #(nth rows %) hits)
        action (if (= op :delete) (:on-delete fk) (:on-update fk))]
    (cond
      (empty? hits) [db [] []]

      (#{:no-action :restrict} action)
      (err/throw! "23503" "update or delete on table \"%s\" violates foreign key constraint \"%s\" on table \"%s\""
                  table (:name fk) child-name)

      (and (= :cascade action) (= op :update))
      (let [parent (get-in db [:tables table])
            cols (:columns child)
            new (mapv (fn [row]
                        (let [to (get moved (row-key row (:idxs fk)))]
                          (check-row child
                                     (reduce (fn [r [idx ref-idx]]
                                               (let [col (nth cols idx)]
                                                 (assoc r idx (check-not-null child col
                                                                              (when to
                                                                                (conform (nth to ref-idx)
                                                                                         (:type (nth (:columns parent) ref-idx))
                                                                                         (:type col)))))))
                                             row
                                             (map vector (:idxs fk) (:ref-idxs fk)))
                                     ctx)))
                      old)]
        [(assoc-in db [:tables child-name]
                   (assoc child
                          :rows (into (reduce #(assoc %1 %2 nil) rows hits) new)
                          :uniques (-> (:uniques child) (unindex-rows old) (index-rows new (count rows)))))
         [{:table child-name :op :update :removed old :added new}]
         [{:table child-name :added new}]])

      (= :cascade action)
      [(assoc-in db [:tables child-name]
                 (-> child
                     (assoc :rows (reduce #(assoc %1 %2 nil) rows hits))
                     (update :uniques unindex-rows old)))
       [{:table child-name :op :delete :removed old}]
       []]

      :else
      (let [new (set-columns child fk action old ctx)]
        [(assoc-in db [:tables child-name]
                   (assoc child
                          :rows (into (reduce #(assoc %1 %2 nil) rows hits) new)
                          :uniques (-> (:uniques child) (unindex-rows old) (index-rows new (count rows)))))
         [{:table child-name :op :update :removed old :added new}]
         [{:table child-name :added new}]]))))

(defn- parent-actions
  "applies ON DELETE / ON UPDATE actions for rows removed from referenced tables,
  returning the new db and the child rows the actions rewrote"
  [db changes ctx]
  (loop [db db queue (vec (filter #(seq (:removed %)) changes)) rewritten []]
    (if (empty? queue)
      [db rewritten]
      (let [{:keys [table op removed added]} (first queue)
            refs (for [[child-name child] (:tables db) fk (:fks child) :when (= table (:ref-table fk))]
                   [child-name fk])
            [db queue rewritten]
            (reduce (fn [[db queue rewritten] [_ fk :as ref]]
                      (let [parent (get-in db [:tables table])
                            gone (into #{} (comp (keep #(row-key % (:ref-idxs fk)))
                                                 (remove #(key-present? parent (:ref-columns fk) %)))
                                       removed)]
                        (if (empty? gone)
                          [db queue rewritten]
                          (let [moved (when (= op :update)
                                        (zipmap (map #(row-key % (:ref-idxs fk)) removed) added))
                                [db follow rows] (apply-action db table op ref gone moved ctx)]
                            [db (into queue follow) (into rewritten rows)]))))
                    [db (subvec queue 1) rewritten]
                    refs)]
        (recur db queue rewritten)))))

(defn- check-references
  "every written row's foreign keys must point at existing rows"
  [db changes]
  (doseq [{:keys [table added]} changes
          :when (seq added)
          :let [t (get-in db [:tables table])]
          fk (:fks t)
          :let [parent (get-in db [:tables (:ref-table fk)])]
          row added
          :let [k (row-key row (:idxs fk))]
          :when (and k (not (key-present? parent (:ref-columns fk) k)))]
    (err/throw! "23503" "insert or update on table \"%s\" violates foreign key constraint \"%s\"" table (:name fk))))

(defn- enforce-foreign-keys
  "postgres checks foreign keys once the statement's rows are all written"
  [db changes ctx]
  (if (not-any? (comp seq :fks) (vals (:tables db)))
    db
    (let [[db rewritten] (parent-actions db changes ctx)]
      (check-references db (into (vec changes) rewritten))
      db)))

;; aggregates

(defn- aggregate?
  [ast]
  (and (vector? ast) (= :fn (first ast)) (contains? aggregate-names (second ast))))

(defn- window-exprs
  "applies f to every expression inside a window call"
  [w f]
  (cond-> w
    (vector? (:args w)) (update :args #(mapv f %))
    (:filter w) (update :filter f)
    true (update-in [:spec :partition] #(mapv f %))
    true (update-in [:spec :order] (fn [os] (mapv #(update % :expr f) os)))))

(defn- contains-aggregate?
  [ast]
  (boolean (or (aggregate? ast)
               (and (vector? ast) (= :window (first ast))
                    (let [found (volatile! false)]
                      (window-exprs (second ast) #(do (when (contains-aggregate? %) (vreset! found true)) %))
                      @found))
               (and (vector? ast) (some contains-aggregate? ast)))))

(defn- contains-window?
  [ast]
  (boolean (and (vector? ast) (or (= :window (first ast)) (some contains-window? ast)))))

(defn- extract-windows
  "replaces window calls with [:win i], collecting the calls into the volatile wins"
  [ast wins]
  (cond
    (and (vector? ast) (= :window (first ast)))
    (let [w (second ast)]
      (window-exprs w #(when (contains-window? %) (err/throw! "42P20" "window function calls cannot be nested")))
      [:win (or (first (keep-indexed (fn [i x] (when (= x w) i)) @wins))
                (dec (count (vswap! wins conj w))))])
    (vector? ast) (mapv #(extract-windows % wins) ast)
    :else ast))

(defn- extract-aggregates
  "replaces aggregate calls with [:agg i], collecting the calls into the volatile aggs"
  [ast aggs]
  (cond
    (and (vector? ast) (= :window (first ast))) [:window (window-exprs (second ast) #(extract-aggregates % aggs))]
    (aggregate? ast) (do (when (contains-aggregate? (nth ast 2))
                           (err/throw! "42803" "aggregate function calls cannot be nested"))
                         [:agg (or (first (keep-indexed (fn [i a] (when (= a ast) i)) @aggs))
                                   (dec (count (vswap! aggs conj ast))))])
    (vector? ast) (mapv #(extract-aggregates % aggs) ast)
    :else ast))

(defn- distinct-by
  "keeps the first item for each key"
  [k items]
  (first (reduce (fn [[out seen] item]
                   (let [kv (k item)]
                     (if (contains? seen kv) [out seen] [(conj out item) (conj seen kv)])))
                 [[] #{}]
                 items)))

(defn- ->numeric
  ^BigDecimal [v]
  (types/coerce v :numeric nil))

(declare sort-rows compile-aggregate*)

(defn- compile-aggregate
  "{:f (fn [rows ctx]) :type t} computing one aggregate over a group's rows"
  [scope [_ fname args flag order-by filter]]
  (let [;; postgres sorts to find distinct values, so they come out in order
        order-by (or (seq order-by)
                     (when (and (= flag :distinct) (sequential? args))
                       [{:expr (first args) :asc true}]))
        ordered (fn [{:keys [f] :as x}]
                  (if (seq order-by)
                    ;; ORDER BY inside the call sorts the group's rows first
                    (let [ks (mapv (fn [{:keys [expr asc nulls]}]
                                     {:f (:f (compile-expr scope expr))
                                      :asc asc
                                      :nulls-first (if nulls (= nulls :first) (not asc))})
                                   order-by)]
                      (-> x (dissoc :acc) (assoc :f (fn [rows ctx] (f (sort-rows ks ctx rows) ctx)))))
                    x))
        filtered (fn [x]
                   (if filter
                     (let [{pred :f t :type} (compile-expr scope filter)
                           f (:f x)]
                       (when-not (#{:bool :unknown :dynamic} t)
                         (err/throw! "42804" "argument of FILTER must be type boolean, not type %s" (types/type-name t)))
                       (when (contains-aggregate? filter)
                         (err/throw! "42803" "aggregate functions are not allowed in FILTER"))
                       (cond-> (assoc x :f (fn [rows ctx] (f (filterv #(true? (pred % ctx)) rows) ctx)))
                         (:acc x) (update-in [:acc :step] (fn [step] (fn [s row ctx] (if (true? (pred row ctx)) (step s row ctx) s))))))
                     x))]
    (filtered (ordered (compile-aggregate* scope fname args flag)))))

(defn- compile-aggregate*
  [scope fname args flag]
  (let [xs (when (sequential? args) (mapv #(compile-expr scope %) args))
        [x sep] xs
        t (:type x)
        values (fn [rows ctx]
                 (cond->> (into [] (comp (map #((:f x) % ctx)) (remove nil?)) rows)
                   (= flag :distinct) (distinct-by index-key)))
        no-fn #(err/throw! "42883" "function %s(%s) does not exist"
                           fname (str/join ", " (map (comp types/type-name :type) xs)))
        arity (fn [n] (when-not (= n (count xs)) (no-fn)))
        over (fn [f] (fn [rows ctx] (let [vs (values rows ctx)] (when (seq vs) (f vs)))))
        ;; running form for window frames that only grow: state starts nil, the first non-null value seeds it
        running (fn [agg seed combine finish]
                  (if (= flag :distinct)
                    agg
                    (assoc agg :acc {:init nil
                                     :step (fn [state row ctx]
                                             (let [v ((:f x) row ctx)]
                                               (cond (nil? v) state (nil? state) (seed v) :else (combine state v))))
                                     :done #(some-> % finish)})))
        add-numeric (fn [^BigDecimal a v] (.add a (->numeric v)))]
    (case fname
      "count" (if (= args :star)
                {:f (fn [rows _] (long (count rows))) :type :int8
                 :acc {:init 0 :step (fn [n _ _] (inc (long n))) :done long}}
                (do (arity 1)
                    (cond-> {:f (fn [rows ctx] (long (count (values rows ctx)))) :type :int8}
                      (not= flag :distinct)
                      (assoc :acc {:init 0 :step (fn [n row ctx] (if (nil? ((:f x) row ctx)) n (inc (long n)))) :done long}))))
      "sum" (do (arity 1)
                (case t
                  (:int2 :int4) (running {:f (over #(reduce + 0 (map long %))) :type :int8} long + identity)
                  (:int8 :numeric) (running {:f (over #(reduce add-numeric BigDecimal/ZERO %)) :type :numeric}
                                            ->numeric add-numeric identity)
                  :float4 (running {:f (over #(float (reduce + 0.0 (map double %)))) :type :float4} double + float)
                  :float8 (running {:f (over #(reduce + 0.0 (map double %))) :type :float8} double + identity)
                  (no-fn)))
      "avg" (do (arity 1)
                (case t
                  (:int2 :int4 :int8 :numeric)
                  (running {:f (over #(numeric-arith :/ (reduce add-numeric BigDecimal/ZERO %) (BigDecimal/valueOf (long (count %)))))
                            :type :numeric}
                           (fn [v] [(->numeric v) 1])
                           (fn [[s n] v] [(add-numeric s v) (inc (long n))])
                           (fn [[s n]] (numeric-arith :/ s (BigDecimal/valueOf (long n)))))
                  (:float4 :float8) (running {:f (over #(/ (reduce + 0.0 (map double %)) (count %))) :type :float8}
                                             (fn [v] [(double v) 1])
                                             (fn [[s n] v] [(+ (double s) (double v)) (inc (long n))])
                                             (fn [[s n]] (/ (double s) (long n))))
                  (no-fn)))
      ("min" "max") (do (arity 1)
                        (let [better? (if (= fname "min") pos? neg?)
                              cmp (comparator-for t)
                              pick (fn [a b] (if (better? (cmp a b)) b a))]
                          (running {:f (over #(reduce pick %)) :type (if (= t :unknown) :text t)}
                                   identity pick identity)))
      ("bool_and" "every") (do (arity 1)
                               (when-not (= t :bool) (no-fn))
                               {:f (over #(every? true? %)) :type :bool})
      "bool_or" (do (arity 1)
                    (when-not (= t :bool) (no-fn))
                    {:f (over #(boolean (some true? %))) :type :bool})
      "string_agg" (do (arity 2)
                       (when-not (or (= t :unknown) (= :string (types/category t))) (no-fn))
                       {:f (fn [rows ctx]
                             (let [pairs (cond->> (keep (fn [r] (when-some [v ((:f x) r ctx)]
                                                                  [(text-of v t) ((:f sep) r ctx)]))
                                                        rows)
                                           (= flag :distinct) (distinct-by first))]
                               (when (seq pairs)
                                 (reduce (fn [acc [v delim]] (str acc delim v)) (ffirst pairs) (rest pairs)))))
                        :type :text})
      ;; array_agg and jsonb_agg keep nulls
      "array_agg" (do (arity 1)
                      {:f (fn [rows ctx]
                            (when (seq rows)
                              (cond->> (mapv #(conform ((:f x) % ctx) t (if (= t :unknown) :text t)) rows)
                                (= flag :distinct) (distinct-by index-key))))
                       :type (cond (types/array-elem t) t (#{:unknown :dynamic} t) (types/array-of :text) :else (types/array-of t))})
      "jsonb_agg" (do (arity 1)
                      {:f (fn [rows ctx]
                            (when (seq rows)
                              (json/from-data (cond->> (mapv #(json-scalar ((:f x) % ctx)) rows)
                                                (= flag :distinct) (distinct-by json/normalize)))))
                       :type :jsonb})
      ;; json keeps each value's own text, joined the way postgres writes it
      "json_agg" (do (arity 1)
                     {:f (fn [rows ctx]
                           (when (seq rows)
                             (let [vs (cond->> (mapv #((:f x) % ctx) rows)
                                        (= flag :distinct) (distinct-by index-key))]
                               (json/json-value (str "[" (str/join ", " (map json-text vs)) "]")))))
                      :type :json})
      "json_object_agg" (do (arity 2)
                            {:f (fn [rows ctx]
                                  (when (seq rows)
                                    (json/json-value
                                     (str "{ "
                                          (str/join ", " (map (fn [r]
                                                                (let [k ((:f x) r ctx)]
                                                                  (when (nil? k) (err/throw! "22004" "field name must not be null"))
                                                                  (str (json/data->text (types/text-form k)) " : " (json-text ((:f sep) r ctx)))))
                                                              rows))
                                          " }"))))
                             :type :json})
      "jsonb_object_agg" (do (arity 2)
                             {:f (fn [rows ctx]
                                   (when (seq rows)
                                     (json/from-data
                                      (into {} (map (fn [r]
                                                      (let [k ((:f x) r ctx)]
                                                        (when (nil? k) (err/throw! "22004" "field name must not be null"))
                                                        [(types/text-form k) (json-scalar ((:f sep) r ctx))]))
                                                    rows)))))
                              :type :jsonb}))))

(defn- entry-ref
  [entry]
  [:colref (or (:idx entry) (:idxs entry))])

(defn- normalize-ast
  "resolves column references so equivalent expressions compare equal"
  [scope ast]
  (cond
    (and (vector? ast) (= :col (first ast)) (= 3 (count ast)) (string? (nth ast 2)))
    (let [col (resolve-column scope (nth ast 1) (nth ast 2))]
      (if (:outer col) [:outer-ref (:outer col) (entry-ref (:entry col))] (entry-ref col)))
    (and (vector? ast) (= :ref (first ast)) (map? (second ast))) (entry-ref (second ast))
    (subquery-node? ast) ast
    (vector? ast) (mapv #(normalize-ast scope %) ast)
    :else ast))

(defn- ordinal
  [[op a b]]
  (when (and (= op :lit) (integer? a) (#{:int4 :int8} b)) a))

(defn- output-alias
  "output column named by an unqualified reference that isn't an input column"
  [scope expanded [op a b]]
  (when (and (= op :col) (nil? a) (not-any? #(= b (:name %)) scope))
    (first (filter #(= b (:label %)) expanded))))

(defn- resolve-group-by
  "GROUP BY accepts output positions and output aliases as well as input expressions"
  [scope expanded group-by]
  (mapv (fn [g]
          (if-let [n (ordinal g)]
            (:expr (or (get expanded (dec n))
                       (err/throw! "42P10" "GROUP BY position %d is not in select list" n)))
            (or (:expr (output-alias scope expanded g)) g)))
        group-by))

(defn- grouping-checker
  "rejects bare columns that are neither grouped nor functionally dependent on a grouped primary key"
  [scope group-exprs]
  (let [grouped (set (map #(normalize-ast scope %) group-exprs))
        grouped-cols (set (keep #(when (= :colref (first %)) (second %)) grouped))
        pk-grouped? (fn [col] (let [pk (:pk col)] (and (seq pk) (every? grouped-cols pk))))]
    (fn check [ast]
      (cond
        (not (vector? ast)) nil
        (grouped (normalize-ast scope ast)) nil
        (= :agg (first ast)) nil
        (#{:col :ref} (first ast)) (let [col (if (= :ref (first ast))
                                               (second ast)
                                               (resolve-column scope (nth ast 1) (nth ast 2)))]
                                     (when-not (or (:outer col) (grouped-cols (or (:idx col) (:idxs col))) (pk-grouped? col))
                                       (err/throw! "42803" "column \"%s.%s\" must appear in the GROUP BY clause or be used in an aggregate function"
                                                   (:source col) (:name col))))
        :else (run! check (if (keyword? (first ast)) (rest ast) ast))))))

(defn- group-rows
  "one row per group: a representative input row followed by the aggregate values"
  [{:keys [group-xs aggs width]} ctx rows]
  (let [groups (if (seq group-xs)
                 (let [m (java.util.LinkedHashMap.)
                       key-of (if (= 1 (count group-xs))
                                (let [f (:f (first group-xs))] #(index-key (f % ctx)))
                                (fn [r] (mapv #(index-key ((:f %) r ctx)) group-xs)))]
                   (run! (fn [r]
                           (let [k (key-of r)
                                 ^java.util.ArrayList l (or (.get m k)
                                                            (let [l (java.util.ArrayList.)] (.put m k l) l))]
                             (.add l r)))
                         rows)
                   (.values m))
                 ;; aggregates without GROUP BY always produce one row
                 [rows])]
    (mapv (fn [g] (into (or (first g) (vec (repeat width nil))) (map #((:f %) g ctx)) aggs))
          groups)))

;; select

(defn- order-key
  [scope expanded outs {:keys [expr asc nulls]} check]
  (let [n (ordinal expr)
        alias-match (output-alias scope expanded expr)
        x (cond
            n (or (get outs (dec n))
                  (err/throw! "42P10" "ORDER BY position %d is not in select list" n))
            alias-match (nth outs (.indexOf ^java.util.List expanded alias-match))
            :else (do (check expr) (compile-expr scope expr)))]
    {:f (:f x)
     :cmp (comparator-for (:type x))
     :asc asc
     ;; postgres treats null as larger than any value
     :nulls-first (if nulls (= nulls :first) (not asc))}))

(defn- sort-rows
  "stable sort. each row's keys are computed once, then the rows are sorted by them"
  [order-keys ctx rows]
  (if (or (empty? order-keys) (empty? rows))
    rows
    (let [ks (object-array order-keys)
          nk (alength ks)
          decorated (to-array (map (fn [row]
                                     (let [a (object-array (inc nk))]
                                       (dotimes [i nk] (aset a i ((:f (aget ks i)) row ctx)))
                                       (aset a nk row)
                                       a))
                                   rows))]
      (java.util.Arrays/sort decorated
                             (fn [^objects a ^objects b]
                               (loop [i 0]
                                 (if (= i nk)
                                   0
                                   (let [{:keys [asc nulls-first cmp]} (aget ks i)
                                         x (aget a i)
                                         y (aget b i)
                                         c (long (cond
                                                   (and (nil? x) (nil? y)) 0
                                                   (nil? x) (if nulls-first -1 1)
                                                   (nil? y) (if nulls-first 1 -1)
                                                   asc ((or cmp compare-values) x y)
                                                   :else ((or cmp compare-values) y x)))]
                                     (if (zero? c) (recur (inc i)) c))))))
      (mapv (fn [^objects a] (aget a nk)) decorated))))

(defn- row-count
  [x ctx state what]
  (when x
    (when-let [n ((:f x) [] ctx)]
      (when (neg? (long n))
        (err/throw! state "%s must not be negative" what))
      (long n))))

;; joins

(def ^:private ^java.util.concurrent.ConcurrentHashMap tables-cache (java.util.concurrent.ConcurrentHashMap.))

(defn- referenced-tables
  "every base table a statement reads or writes, including those inside subqueries"
  [stmt]
  (or (.get tables-cache stmt)
      (let [names (vec (distinct
                        (concat
                         (when (#{:insert :update :delete} (:op stmt)) [(:table stmt)])
                         (for [node (tree-seq coll? seq stmt) :when (and (map? node) (:dml node))]
                           (:table (:dml node)))
                         (for [node (tree-seq coll? seq stmt)
                               :when (and (map? node) (contains? node :items))
                               item (cons (:from node) (map :item (:joins node)))
                               :when (:table item)]
                           (:table item)))))]
        (when (> (.size tables-cache) 10000) (.clear tables-cache))
        (.put tables-cache stmt names)
        names)))

(defn- schemas
  "schema keys of the tables a statement names. names without a table (CTEs, or
  missing tables that planning will report) contribute nil. a view contributes its
  definition and the schemas it reads"
  [db stmt]
  (mapv #(let [k (names/lookup db [:tables :views] %)]
           (or (:schema-key (get-in db [:tables k]))
               (when-let [v (get-in db [:views k])]
                 [:view (:query v) (:columns v) (schemas db (:query v))])))
        (referenced-tables (:orig stmt stmt))))

(declare plan-query run-query cte-rows)

(def ^:dynamic *ctes*
  "WITH queries visible to the query being planned, by name"
  {})

(defn- cte-entries
  [{:keys [columns types tables]} source]
  (mapv (fn [i n t tbl] {:source source :table tbl :name n :type t :idx i})
        (range) columns types tables))

(defn- alias-columns
  "applies a FROM item's column alias list, t AS x(a, b)"
  [entries {:keys [columns alias table]}]
  (if-not columns
    entries
    (do (when (> (count columns) (count entries))
          (err/throw! "42P10" "table \"%s\" has %d columns available but %d columns specified"
                      (or alias table) (count entries) (count columns)))
        (vec (map-indexed (fn [i e] (if (< i (count columns)) (assoc e :name (nth columns i)) e)) entries)))))

(declare source-scope*)

(defn- source-scope
  "plan and scope entries (positions from 0) for one FROM item. a LATERAL item
  sees left, the scope of the items before it"
  ([db item] (source-scope db item nil))
  ([db item left]
   (update (source-scope* db item left) :entries alias-columns item)))

(declare source-scope**)

(defn- source-scope*
  "catalog relations come first for information_schema and pg_catalog names"
  [db item left]
  (let [{qn :table alias :alias} item
        s (names/schema-of qn)
        t (some-> qn names/bare)
        k (when (and qn (not (:subquery item)) (not (catalog/catalog-schema? s)) (not (and (nil? s) (get *ctes* t))))
            (names/lookup db [:tables :views] qn))
        rel (when (and qn (not (:subquery item)) (not k)
                       (or (catalog/catalog-schema? s) (and (nil? s) (not (get *ctes* t)))))
              (catalog/relation s t))]
    (cond
      rel {:source {:kind :catalog :rows (:rows rel) :width (count (:columns rel))}
           :entries (vec (map-indexed (fn [i [n ty]] {:source (or alias t) :table t :name n :type ty :idx i}) (:columns rel)))}
      (catalog/catalog-schema? s) (err/throw! "42P01" "relation \"%s\" does not exist" qn)
      k (source-scope** db (assoc item :table k :alias (or alias t)) left)
      :else (source-scope** db item left))))

(defn- source-scope**
  [db item left]
  (if-let [cte (and (:table item) (get *ctes* (:table item)))]
    {:source (if (:worktable cte)
               {:kind :worktable :key (:worktable cte) :width (count (:columns cte))}
               {:kind :cte :cte cte :width (count (:columns cte))})
     :entries (cte-entries cte (or (:alias item) (:table item)))}
    (if-let [view (and (:table item) (not (:subquery item)) (not (get-in db [:tables (:table item)]))
                       (get-in db [:views (:table item)]))]
      ;; a view reads like a subquery named after it
      (-> (source-scope* db (assoc item :subquery (:query view) :alias (or (:alias item) (names/bare (:table item))) :lateral false) left)
          (update :entries alias-columns {:columns (:columns view) :table (:table item)})
          (update :entries (fn [es] (mapv #(assoc % :table (names/bare (:table item))) es))))
      (if-let [sub (:subquery item)]
        (let [flag (volatile! false)
              plan (if (and (:lateral item) left)
                     (binding [*outer-scopes* (cons left *outer-scopes*)
                               *correlated* (cons flag *correlated*)]
                       (plan-query db sub))
                     (plan-query db sub))]
        ;; a LATERAL subquery that reads nothing to its left is an ordinary derived table
          {:source {:kind (if @flag :lateral :subquery) :plan plan :width (count (:outs plan))}
           :entries (vec (map-indexed (fn [i o]
                                        {:source (:alias item) :table (:table o) :name (:label o)
                                         :type (if (#{:unknown :dynamic} (:type o)) :text (:type o)) :idx i})
                                      (:outs plan)))})
        (let [t (find-table db (:table item))
              pk (some #(when (:primary %) (:idxs %)) (:uniques t))]
          {:source {:kind :table :table (:table item) :width (count (:columns t))}
           :entries (mapv #(assoc % :pk pk) (table-scope t (or (:alias item) (:table item))))})))))

(defn- shift-entries
  [entries offset]
  (mapv (fn [e]
          (-> e
              (update :idx + offset)
              (update :pk (fn [pk] (some->> pk (mapv #(+ % offset)))))))
        entries))

(defn- ast-positions
  "row positions an expression reads"
  [scope ast]
  (cond
    (not (vector? ast)) #{}
    (and (= :col (first ast)) (string? (nth ast 2 nil))) (if-let [col (local-column scope (nth ast 1) (nth ast 2))]
                                                           (set (entry-idxs col))
                                                           #{})
    (and (= :ref (first ast)) (map? (second ast))) (set (entry-idxs (second ast)))
    :else (reduce into #{} (map #(ast-positions scope %) ast))))

(defn- hashable?
  [a b]
  (and (not-any? #{:unknown :dynamic :bpchar :float4 :float8} [a b])
       (= (types/category a) (types/category b))
       (or (not= :datetime (types/category a)) (= a b))))

(defn- localize
  "rewrites direct entry references for a scope whose positions start at offset"
  [ast offset]
  (walk/prewalk (fn [x]
                  (if (and (vector? x) (= :ref (first x)) (map? (second x)))
                    [:ref (update (second x) :idx - offset)]
                    x))
                ast))

(defn- hash-keys
  "equality conditions between the left and right side, usable as hash join keys.
  right keys are compiled against the right source alone so they read its rows directly"
  [scope left-width right-local on]
  (let [left? (fn [ps] (and (seq ps) (every? #(< % left-width) ps)))
        right? (fn [ps] (and (seq ps) (every? #(>= % left-width) ps)))
        pairs (for [[op o l r] (when on (conjuncts on))
                    :when (and (= op :cmp) (= o :=) (not (contains-subquery? l)) (not (contains-subquery? r)))
                    :let [lp (ast-positions scope l)
                          rp (ast-positions scope r)]
                    [la ra] (cond
                              (and (left? lp) (right? rp)) [[l r]]
                              (and (right? lp) (left? rp)) [[r l]]
                              :else [])
                    :let [lx (compile-expr scope la)
                          rx (compile-expr right-local (localize ra left-width))]
                    :when (hashable? (:type lx) (:type rx))]
                [(:f lx) (:f rx)])]
    (when (seq pairs)
      {:left (mapv first pairs) :right (mapv second pairs)})))

(defn- plan-join
  [db {:keys [scope star width aliases] :as acc} {:keys [kind natural item on using]}]
  (let [{:keys [source entries]} (source-scope db item scope)
        _ (when (and (= :lateral (:kind source)) (#{:right :full} kind))
            (err/throw! "42P10" "invalid reference to FROM-clause entry for table \"%s\"" (or (:alias item) "*subquery*")))
        source (assoc source :offset width :local entries)
        right (shift-entries entries width)
        ;; unaliased tables conflict only when they are the same relation
        alias (or (:alias item) (some->> (:table item) (names/resolve-name db [:tables :views])))
        _ (when (and alias (contains? aliases alias))
            (err/throw! "42712" "table name \"%s\" specified more than once" alias))
        using (cond
                using using
                natural (let [right-names (set (map :name right))]
                          (filterv right-names (distinct (map :name star))))
                :else nil)
        left-cols (mapv #(resolve-column scope nil %) using)
        right-cols (mapv #(resolve-column right nil %) using)
        on (if (seq using)
             (reduce (fn [a b] [:and a b]) (map (fn [l r] [:cmp := [:ref l] [:ref r]]) left-cols right-cols))
             on)
        merged (mapv (fn [col-name l r]
                       (let [lf (entry-fn l)
                             rf (entry-fn r)]
                         {:source nil
                          :name col-name
                          :merged true
                          :type (common-type "JOIN/USING" [(:type l) (:type r)])
                          :idxs (into (entry-idxs l) (entry-idxs r))
                          :table (case kind :right (:table r) :full nil (:table l))
                          :pick (case kind
                                  :right #(rf % nil)
                                  :full #(let [v (lf % nil)] (if (some? v) v (rf % nil)))
                                  #(lf % nil))}))
                     using left-cols right-cols)
        scope' (-> scope (into right) (into merged))]
    (assoc acc
           :scope scope'
           :star (if (seq using)
                   (-> merged (into (remove (set left-cols) star)) (into (remove (set right-cols) right)))
                   (if (:hidden item) star (into star right)))
           :width (+ width (:width source))
           :aliases (cond-> aliases alias (conj alias))
           :sources (conj (:sources acc) source)
           :joins (conj (:joins acc)
                        {:kind kind
                         :left-width width
                         :right-width (:width source)
                         :on (when on (:f (compile-expr scope' on)))
                         :on-ast on
                         :hash (hash-keys scope' width entries on)}))))

(defn- plan-from
  [db from joins]
  (if-not from
    {:scope [] :star [] :width 0 :sources [] :joins []}
    (let [{:keys [source entries]} (source-scope db from)
          alias (or (:alias from) (some->> (:table from) (names/resolve-name db [:tables :views])))]
      (reduce #(plan-join db %1 %2)
              {:scope entries :star entries :width (:width source)
               :aliases (if alias #{alias} #{}) :sources [(assoc source :offset 0 :local entries)] :joins []}
              joins))))

(defn- null-extended
  "whether an outer join can fill each source's columns with nulls"
  [joins source-count]
  (mapv (fn [k]
          (boolean (or (and (pos? k) (#{:left :full} (:kind (nth joins (dec k)))))
                       (some #(#{:right :full} (:kind %)) (drop k joins)))))
        (range source-count)))

(defn- push-down
  "moves WHERE conjuncts that read a single source into that source's scan.
  sources an outer join can null-extend keep their conditions after the join"
  [{:keys [scope sources joins] :as from-plan} where]
  (if (or (nil? where) (empty? joins))
    [from-plan where]
    (let [nullable (null-extended joins (count sources))
          owner (fn [ast]
                  (let [ps (ast-positions scope ast)]
                    (when (and (seq ps) (not (contains-subquery? ast)))
                      (first (keep-indexed (fn [k {:keys [offset width]}]
                                             (when (and (not (nullable k))
                                                        (every? #(and (<= offset %) (< % (+ offset width))) ps))
                                               k))
                                           sources)))))
          parts (group-by #(or (owner %) :rest) (conjuncts where))
          sources (vec (map-indexed (fn [k src]
                                      (if-let [cs (seq (get parts k))]
                                        (assoc src :pred (:f (compile-expr (:local src)
                                                                           (reduce (fn [a b] [:and a b]) cs))))
                                        src))
                                    sources))]
      [(assoc from-plan :sources sources)
       (some->> (seq (:rest parts)) (reduce (fn [a b] [:and a b])))])))

(defn- absorb-where
  "moves WHERE conditions that link the two sides of a cross or inner join into its
  ON clause, so FROM a, b WHERE a.id = b.a_id can hash join"
  [{:keys [scope sources joins] :as from-plan} where]
  (if (or (nil? where) (empty? joins))
    [from-plan where]
    (let [nullable (null-extended joins (count sources))
          source-of (fn [p] (first (keep-indexed (fn [k {:keys [offset width]}]
                                                   (when (and (<= offset p) (< p (+ offset width))) k))
                                                 sources)))
          target (fn [c]
                   (when-not (contains-subquery? c)
                     (let [ks (set (map source-of (ast-positions scope c)))]
                       (when (and (> (count ks) 1) (not (contains? ks nil)) (not-any? nullable ks))
                         (let [j (dec (apply max ks))]
                           (when (#{:cross :inner} (:kind (nth joins j))) j))))))
          by-join (group-by target (conjuncts where))
          and-all #(reduce (fn [a b] [:and a b]) %)]
      [(assoc from-plan :joins
              (vec (map-indexed (fn [j jn]
                                  (if-let [extra (seq (get by-join j))]
                                    (let [on-ast (and-all (cond->> extra (:on-ast jn) (cons (:on-ast jn))))]
                                      (assoc jn
                                             :kind :inner
                                             :on-ast on-ast
                                             :on (:f (compile-expr scope on-ast))
                                             :hash (hash-keys scope (:left-width jn) (:local (nth sources (inc j))) on-ast)))
                                    jn))
                                joins)))
       (some->> (seq (get by-join nil)) and-all)])))

(defn- source-rows
  [db {:keys [pred] :as source} ctx]
  (let [xf (cond-> (remove nil?) pred (comp (filter #(true? (pred % ctx)))))]
    (case (:kind source)
      :tagged (into [] (comp (keep-indexed (fn [i r] (when r (conj r i))))
                             (if pred (filter #(true? (pred % ctx))) identity))
                    (:rows (find-table db (:table source))))
      :table (into [] xf (:rows (find-table db (:table source))))
      :subquery (into [] xf (run-query db (:plan source) ctx))
      :cte (into [] xf (cte-rows db (:cte source) ctx))
      :worktable (into [] xf (get-in ctx [:worktables (:key source)]))
      :catalog (into [] (comp (map vec) xf) ((:rows source) db)))))

(defn- join-rows
  [left-rows right-rows {:keys [kind on hash left-width right-width]} ctx]
  (let [right (vec right-rows)
        blank-left (vec (repeat left-width nil))
        blank-right (vec (repeat right-width nil))
        matched (when (#{:right :full} kind) (boolean-array (count right)))
        ;; a single key skips the key vector; nil means the row can't join
        key-of (fn [fs row]
                 (if (= 1 (count fs))
                   (index-key ((first fs) row ctx))
                   (let [k (mapv #(index-key (% row ctx)) fs)] (when-not (some nil? k) k))))
        build (fn [rows fs]
                (let [m (java.util.HashMap.)]
                  (dotimes [i (count rows)]
                    (when-some [k (key-of fs (nth rows i))]
                      (let [^java.util.ArrayList l (or (.get m k)
                                                       (let [l (java.util.ArrayList.)] (.put m k l) l))]
                        (.add l i))))
                  m))
        out (java.util.ArrayList.)]
    (if (and hash (= kind :inner) (< (count left-rows) (count right)))
      ;; inner joins build the hash table on the smaller side
      (let [left (vec left-rows)
            ^java.util.HashMap m (build left (:left hash))]
        (doseq [r right]
          (when-some [k (key-of (:right hash) r)]
            (doseq [i (.get m k)]
              (let [row (into (nth left i) r)]
                (when (or (nil? on) (true? (on row ctx)))
                  (.add out row)))))))
      (let [candidates (if hash
                         (let [^java.util.HashMap m (build right (:right hash))]
                           (fn [left-row]
                             (if-some [k (key-of (:left hash) left-row)]
                               (or (.get m k) [])
                               [])))
                         (let [all (range (count right))] (fn [_] all)))]
        (doseq [l left-rows]
          (let [found (reduce (fn [found i]
                                (let [row (into l (nth right i))]
                                  (if (or (nil? on) (true? (on row ctx)))
                                    (do (.add out row)
                                        (when matched (aset matched (int i) true))
                                        true)
                                    found)))
                              false
                              (candidates l))]
            (when (and (not found) (#{:left :full} kind))
              (.add out (into l blank-right)))))
        (when matched
          (dotimes [i (count right)]
            (when-not (aget matched i)
              (.add out (into blank-left (nth right i))))))))
    (vec out)))

(defn- lateral-join
  "joins each left row to the rows its LATERAL subquery returns for it"
  [db left-rows {:keys [plan pred]} {:keys [kind on right-width]} ctx]
  (let [blank (vec (repeat right-width nil))
        out (java.util.ArrayList.)]
    (doseq [l left-rows]
      (let [found (reduce (fn [found r]
                            (let [row (into l r)]
                              ;; pushed-down conditions read the enclosing query's scope, so use ctx
                              (if (and (or (nil? pred) (true? (pred r ctx)))
                                       (or (nil? on) (true? (on row ctx))))
                                (do (.add out row) true)
                                found)))
                          false
                          (run-query db plan (assoc ctx :outer (cons l (:outer ctx)))))]
        (when (and (not found) (= kind :left))
          (.add out (into l blank)))))
    (vec out)))

(defn- from-rows
  [db {:keys [sources joins]} ctx]
  (reduce (fn [rows [join source]]
            (if (= :lateral (:kind source))
              (lateral-join db rows source join ctx)
              (join-rows rows (source-rows db source ctx) join ctx)))
          (source-rows db (first sources) ctx)
          (map vector joins (rest sources))))

;; select

(defn- ref-kinds
  "what an expression reads: :local columns, :outer columns of the enclosing query,
  :deep columns further out, or a :subquery"
  [scope ast]
  (cond
    (not (vector? ast)) #{}
    (subquery-node? ast) #{:subquery}
    (and (= :col (first ast)) (string? (nth ast 2 nil)))
    (let [col (resolve-column scope (nth ast 1) (nth ast 2))]
      #{(let [d (:outer col)] (cond (nil? d) :local (zero? d) :outer :else :deep))})
    (and (= :ref (first ast)) (map? (second ast))) #{:local}
    :else (reduce into #{} (map #(ref-kinds scope %) ast))))

(defn- correlation
  "splits a correlated WHERE into equality keys against outer values, conditions on
  this query alone, and the remaining correlated conditions. a correlated subquery
  then hashes its rows once per execution instead of rescanning for every outer row"
  [scope where]
  (when where
    (let [kinds #(ref-kinds scope %)
          and-all (fn [cs] (some->> (seq cs) (reduce (fn [a b] [:and a b]))))
          parts (for [c (conjuncts where)
                      :let [[op o l r] c]]
                  (or (when (and (= op :cmp) (= o :=))
                        (some (fn [[inner outer]]
                                (when (and (= #{:local} (kinds inner)) (= #{:outer} (kinds outer)))
                                  (let [ix (compile-expr scope inner)
                                        ox (compile-expr scope outer)]
                                    (when (hashable? (:type ix) (:type ox))
                                      {:key [(:f ix) (:f ox)]}))))
                              [[l r] [r l]]))
                      (if (every? #{:local} (kinds c)) {:local c} {:corr c})))
          ks (keep :key parts)]
      (when (seq ks)
        {:inner (mapv first ks)
         :outer (mapv second ks)
         :local-where (and-all (keep :local parts))
         :pred (some->> (and-all (keep :corr parts)) (compile-expr scope) :f)
         :cache-key (Object.)}))))

(defn- hash-key
  "index key of the values fs produce for row, nil when any is null"
  [fs row ctx]
  (if (= 1 (count fs))
    (some-> ((first fs) row ctx) index-key)
    (let [k (mapv #(some-> (% row ctx) index-key) fs)]
      (when-not (some nil? k) k))))

(defn- bucketize
  ^java.util.HashMap [fs rows ctx]
  (let [m (java.util.HashMap.)]
    (doseq [row rows]
      (when-some [k (hash-key fs row ctx)]
        (let [^java.util.ArrayList l (or (.get m k) (let [l (java.util.ArrayList.)] (.put m k l) l))]
          (.add l row))))
    m))

(declare compile-window apply-windows)

(defn- plan-select
  [db {:keys [items from joins where group-by having distinct distinct-on order-by limit offset windows lock]}]
  (let [{:keys [scope star width sources] :as from-plan} (plan-from db from joins)
        _ (when lock
            (let [clause (str "FOR " (str/upper-case (str/replace (name (:mode lock)) "-" " ")))]
              (cond
                (seq group-by) (err/throw! "0A000" "%s is not allowed with GROUP BY clause" clause)
                (or distinct distinct-on) (err/throw! "0A000" "%s is not allowed with DISTINCT clause" clause)
                (some #(contains-aggregate? (:expr %)) items) (err/throw! "0A000" "%s is not allowed with aggregate functions" clause)
                (some #(contains-window? (:expr %)) items) (err/throw! "0A000" "%s is not allowed with window functions" clause))))
        _ (when (contains-window? where)
            (err/throw! "42P20" "window functions are not allowed in WHERE"))
        _ (when (some contains-window? group-by)
            (err/throw! "42P20" "window functions are not allowed in GROUP BY"))
        _ (when (contains-window? having)
            (err/throw! "42P20" "window functions are not allowed in HAVING"))
        ;; compiling the whole clause first reports errors the way postgres would
        _ (when where (compile-expr scope where))
        corr (when (seq *outer-scopes*) (correlation scope where))
        where (if corr (:local-where corr) where)
        [from-plan where] (absorb-where from-plan where)
        [from-plan remaining-where] (push-down from-plan where)
        single-table (when (and (= 1 (count sources)) (= :table (:kind (first sources))))
                       (:table (first sources)))
        _ (when (contains-aggregate? where)
            (err/throw! "42803" "aggregate functions are not allowed in WHERE"))
        expanded (expand-items scope star items)
        group-exprs (resolve-group-by scope expanded group-by)
        _ (when (some contains-aggregate? group-exprs)
            (err/throw! "42803" "aggregate functions are not allowed in GROUP BY"))
        grouped? (boolean (or (seq group-exprs)
                              having
                              (some (comp contains-aggregate? :expr) expanded)
                              (some (comp contains-aggregate? :expr) order-by)))
        aggs (volatile! [])
        lift #(if grouped? (extract-aggregates % aggs) %)
        expanded (mapv #(update % :expr lift) expanded)
        having (some-> having lift)
        order-by (mapv #(update % :expr lift) order-by)
        distinct-on (some->> distinct-on (mapv lift))
        wins (volatile! [])
        expanded (mapv #(update % :expr extract-windows wins) expanded)
        order-by (mapv #(update % :expr extract-windows wins) order-by)
        agg-xs (mapv #(compile-aggregate scope %) @aggs)
        check (if grouped? (grouping-checker scope group-exprs) (constantly nil))]
    (when grouped?
      (run! (comp check :expr) expanded)
      (some-> having check))
    (when (and distinct (nil? distinct-on))
      (let [item-asts (set (map #(normalize-ast scope (:expr %)) expanded))]
        (doseq [{:keys [expr]} order-by]
          (when-not (or (ordinal expr)
                        (output-alias scope expanded expr)
                        (item-asts (normalize-ast scope expr)))
            (err/throw! "42P10" "for SELECT DISTINCT, ORDER BY expressions must appear in select list")))))
    (binding [*agg-slots* (into {} (map-indexed (fn [i x] [i {:idx (+ width i) :type (:type x)}]) agg-xs))]
      (let [win-xs (mapv #(compile-window scope windows %) @wins)
            win-base (if grouped? (+ width (count agg-xs)) width)]
        (binding [*win-slots* (into {} (map-indexed (fn [i x] [i {:idx (+ win-base i) :type (:type x)}]) win-xs))]
          (let [outs (compile-outputs scope expanded)
                key-fn #(:f (order-key scope expanded outs % check))]
            {:outs outs
             :windows win-xs
             :from from-plan
             :single-table (when (empty? joins) single-table)
             :access (when (empty? joins)
                       (some-> single-table (->> (find-table db)) (index-access scope where)))
             :pred (when remaining-where (:f (compile-expr scope remaining-where)))
             :corr (some-> corr (dissoc :local-where))
             :grouped grouped?
             :group-xs (mapv #(compile-expr scope %) group-exprs)
             :aggs agg-xs
             :width width
             :having (when having (:f (compile-expr scope having)))
             :order-keys (mapv #(order-key scope expanded outs % check) order-by)
             :distinct (and distinct (nil? distinct-on))
             :distinct-on (some->> distinct-on (mapv #(key-fn {:expr % :asc true})))
             :limit (some->> limit (compile-expr []))
             :offset (some->> offset (compile-expr []))}))))))

;; window functions

(defn- frame-bounds
  "inclusive [start end] row positions of row i's frame within a sorted partition"
  [{:keys [mode start end]} i n peer-start peer-end peer-of offset-of ctx row order-key]
  (let [range-bound (fn [{:keys [kind offset]} edge]
                      ;; RANGE offsets compare the single order key against the current value
                      (let [{kf :f asc :asc} order-key
                            v (kf row ctx)
                            k (offset-of offset row)
                            target (if (nil? v) v
                                       (let [sign (if (= kind :preceding) -1 1)
                                             sign (if asc sign (- sign))]
                                         (if (neg? sign) (.subtract (->numeric v) (->numeric k)) (.add (->numeric v) (->numeric k)))))]
                        [target asc]))
        pos (fn [{:keys [kind offset] :as b} edge]
              (case kind
                :unbounded-preceding 0
                :unbounded-following (dec n)
                :current (case mode :rows i (if (= edge :start) (peer-start i) (peer-end i)))
                (:preceding :following)
                (case mode
                  :rows (let [k (long (offset-of offset row))]
                          (if (= kind :preceding) (- i k) (+ i k)))
                  :groups (let [k (long (offset-of offset row))
                                g ((if (= kind :preceding) - +) (peer-of i) k)]
                            [:group g edge])
                  :range [:range (range-bound b edge) edge])))]
    [(pos start :start) (pos end :end)]))

(defn- same-keys?
  "true when two rows agree on every key, nulls counting as equal"
  [keys ctx a b]
  (every? (fn [{:keys [f cmp]}]
            (let [x (f a ctx) y (f b ctx)]
              (if (or (nil? x) (nil? y)) (and (nil? x) (nil? y)) (zero? (long ((or cmp compare-values) x y))))))
          keys))

(defn- window-values
  "values of one window function for a sorted partition"
  [{:keys [kind arg-fs agg frame order-keys type]} part ctx]
  (let [n (count part)
        ;; peer groups: rows with equal ORDER BY values
        peer-of (int-array n)
        group-starts (java.util.ArrayList.)
        _ (dotimes [i n]
            (when (or (zero? i) (not (same-keys? order-keys ctx (nth part i) (nth part (dec i)))))
              (.add group-starts i))
            (aset peer-of i (dec (.size group-starts))))
        ngroups (.size group-starts)
        group-start (fn [g] (.get group-starts (int g)))
        group-end (fn [g] (if (< (inc g) ngroups) (dec (.get group-starts (int (inc g)))) (dec n)))
        peer-start (fn [i] (group-start (aget peer-of i)))
        peer-end (fn [i] (group-end (aget peer-of i)))
        arg (fn [j r] ((nth arg-fs j) r ctx))
        offset-of (fn [f r]
                    (let [v ((:f f) r ctx)]
                      (when (nil? v) (err/throw! "22013" "frame starting offset must not be null"))
                      (when (neg? (compare v 0)) (err/throw! "22013" "frame starting offset must not be negative"))
                      v))
        resolve (fn [p i]
                  (if (vector? p)
                    (let [[k a edge] p]
                      (case k
                        :group (if (= edge :start)
                                 (if (< a 0) 0 (if (>= a ngroups) n (group-start a)))
                                 (if (< a 0) -1 (if (>= a ngroups) (dec n) (group-end a))))
                        :range (let [[target asc] a
                                     {kf :f} (first order-keys)
                                     cmp (fn [r] (let [v (kf r ctx)]
                                                   (if (or (nil? v) (nil? target)) nil (compare (->numeric v) target))))]
                                 (if (nil? target)
                                   (if (= edge :start) (peer-start i) (peer-end i))
                                   (if (= edge :start)
                                     (or (first (filter #(let [c (cmp (nth part %))] (and c (if asc (>= c 0) (<= c 0)))) (range n))) n)
                                     (or (last (filter #(let [c (cmp (nth part %))] (and c (if asc (<= c 0) (>= c 0)))) (range n))) -1))))))
                    p))
        frame-of (fn [i]
                   (let [[s e] (frame-bounds frame i n peer-start peer-end #(aget peer-of %) offset-of ctx (nth part i) (first order-keys))]
                     [(max 0 (resolve s i)) (min (dec n) (resolve e i))]))
        frame-rows (fn [[s e]] (if (> s e) [] (subvec part s (inc e))))]
    (case kind
      "row_number" (mapv #(long (inc %)) (range n))
      "rank" (mapv #(long (inc (peer-start %))) (range n))
      "dense_rank" (mapv #(long (inc (aget peer-of %))) (range n))
      "percent_rank" (mapv #(if (= n 1) 0.0 (/ (double (peer-start %)) (dec n))) (range n))
      "cume_dist" (mapv #(/ (double (inc (peer-end %))) n) (range n))
      "ntile" (mapv (fn [i]
                      (let [k (arg 0 (nth part i))]
                        (when (and k (<= (long k) 0)) (err/throw! "22014" "argument of ntile must be greater than zero"))
                        (when k
                          (let [k (min (long k) n)
                                size (quot n k)
                                extra (rem n k)
                                big (* extra (inc size))]
                            (int (if (< i big) (inc (quot i (inc size))) (+ extra 1 (quot (- i big) size))))))))
                    (range n))
      ("lag" "lead")
      (mapv (fn [i]
              (let [r (nth part i)
                    off (if (> (count arg-fs) 1) (arg 1 r) 1)]
                (when (some? off)
                  (let [j (if (= kind "lag") (- i (long off)) (+ i (long off)))]
                    (if (< -1 j n)
                      (arg 0 (nth part j))
                      (when (> (count arg-fs) 2) (arg 2 r)))))))
            (range n))
      ("first_value" "last_value" "nth_value")
      (mapv (fn [i]
              (let [[s e] (frame-of i)]
                (when (<= s e)
                  (case kind
                    "first_value" (arg 0 (nth part s))
                    "last_value" (arg 0 (nth part e))
                    "nth_value" (let [k (arg 1 (nth part i))]
                                  (when (and k (<= (long k) 0)) (err/throw! "22016" "argument of nth_value must be greater than zero"))
                                  (when (and k (<= (+ s (dec (long k))) e))
                                    (arg 0 (nth part (+ s (dec (long k)))))))))))
            (range n))
      ;; aggregates over the frame; consecutive rows with the same frame share a result
      (let [f (:f agg)
            out (object-array n)]
        (if-let [{:keys [init step done]} (when (= :unbounded-preceding (:kind (:start frame))) (:acc agg))]
          ;; frames that start at the partition's first row only grow, so one running state serves every row
          (loop [i 0 state init upto -1]
            (when (< i n)
              (let [[_ e] (frame-of i)
                    [state upto] (loop [state state upto upto]
                                   (if (< upto e)
                                     (recur (step state (nth part (inc upto)) ctx) (inc upto))
                                     [state upto]))]
                (aset out i (if (neg? e) (done init) (done state)))
                (recur (inc i) state upto))))
          (loop [i 0 prev nil prev-v nil]
            (when (< i n)
              (let [fr (frame-of i)
                    v (if (= fr prev) prev-v (f (frame-rows fr) ctx))]
                (aset out i v)
                (recur (inc i) fr v)))))
        (vec out)))))

(defn- apply-windows
  "appends each window function's value to every row. rows end up in the last window's order"
  [windows ctx rows]
  (reduce (fn [rows {:keys [partition-keys order-keys] :as w}]
            (let [sorted (vec (sort-rows (into partition-keys order-keys) ctx rows))
                  n (count sorted)
                  out (transient [])]
              (loop [start 0 out out]
                (if (< start n)
                  (let [first-row (nth sorted start)
                        end (loop [j (inc start)]
                              (if (and (< j n) (same-keys? partition-keys ctx first-row (nth sorted j))) (recur (inc j)) j))
                        part (subvec sorted start end)
                        vs (window-values w part ctx)]
                    (recur end (loop [i 0 out out]
                                 (if (< i (- end start))
                                   (recur (inc i) (conj! out (conj (nth part i) (nth vs i))))
                                   out))))
                  (persistent! out)))))
          rows
          windows))

(defn- compile-window
  "plans one window function call against the query's scope"
  [scope named {fname :fn :keys [args distinct filter order-by window-name spec] :as w}]
  (let [base (when window-name
               (or (get named window-name) (err/throw! "42704" "window \"%s\" does not exist" window-name)))
        {:keys [partition order frame]} (if base
                                          (merge-with #(if (or (nil? %2) (and (coll? %2) (empty? %2))) %1 %2) base spec)
                                          spec)
        okey (fn [{:keys [expr asc nulls]}]
               (let [x (compile-expr scope expr)]
                 {:f (:f x) :cmp (comparator-for (:type x)) :asc asc :nulls-first (if nulls (= nulls :first) (not asc)) :type (:type x)}))
        order-keys (mapv okey order)
        partition-keys (mapv #(okey {:expr % :asc true}) partition)
        frame (or frame (if (seq order)
                          {:mode :range :start {:kind :unbounded-preceding} :end {:kind :current}}
                          {:mode :rows :start {:kind :unbounded-preceding} :end {:kind :unbounded-following}}))
        frame (update-vals frame #(if (and (map? %) (:offset %)) (update % :offset (fn [o] (compile-expr [] o))) %))
        _ (when (and (= :range (:mode frame))
                     (some #(#{:preceding :following} (:kind %)) [(:start frame) (:end frame)])
                     (not= 1 (count order)))
            (err/throw! "42P20" "RANGE with offset PRECEDING/FOLLOWING requires exactly one ORDER BY column"))
        arg-xs (when (vector? args) (mapv #(compile-expr scope %) args))
        common {:kind fname :partition-keys partition-keys :order-keys order-keys
                :frame frame :arg-fs (mapv :f arg-xs)}]
    (cond
      (aggregate-names fname)
      (do (when distinct (err/throw! "0A000" "DISTINCT is not implemented for window functions"))
          (when (seq order-by) (err/throw! "0A000" "aggregate ORDER BY is not implemented for window functions"))
          (let [agg (compile-aggregate scope [:fn fname args nil nil filter])]
            (assoc common :agg agg :type (:type agg))))

      (window-only-names fname)
      (do (when filter (err/throw! "0A000" "FILTER is not implemented for non-aggregate window functions"))
          (let [n (count arg-xs)
                bad #(err/throw! "42883" "function %s does not exist" fname)]
            (case fname
              ("row_number" "rank" "dense_rank") (do (when (pos? n) (bad)) (assoc common :type :int8))
              ("percent_rank" "cume_dist") (do (when (pos? n) (bad)) (assoc common :type :float8))
              "ntile" (do (when-not (= 1 n) (bad)) (assoc common :type :int4))
              ("lag" "lead") (do (when-not (<= 1 n 3) (bad))
                                 (let [t (if (= 3 n) (common-type "lag" [(:type (first arg-xs)) (:type (nth arg-xs 2))]) (:type (first arg-xs)))]
                                   (cond-> (assoc common :type (if (= t :unknown) :text t))
                                     (= 3 n) (assoc :arg-fs (let [[a o d] arg-xs]
                                                              [(fn [r c] (conform ((:f a) r c) (:type a) t))
                                                               (:f o)
                                                               (fn [r c] (conform ((:f d) r c) (:type d) t))])))))
              ("first_value" "last_value") (do (when-not (= 1 n) (bad)) (assoc common :type (:type (first arg-xs))))
              "nth_value" (do (when-not (= 2 n) (bad)) (assoc common :type (:type (first arg-xs)))))))

      :else (err/throw! "42809" "OVER specified, but %s is not a window function nor an aggregate function" fname))))

(defn- filtered-rows
  "input rows that pass WHERE, before grouping"
  [db {:keys [from single-table access pred corr]} ctx]
  (let [keep-matching (fn [rows] (if pred (filterv #(true? (pred % ctx)) rows) rows))
        base (fn []
               (cond
                 single-table (candidate-rows (find-table db single-table) access pred ctx)
                 (seq (:sources from)) (keep-matching (from-rows db from ctx))
                 :else (keep-matching [[]])))]
    (if-let [{:keys [inner outer cache-key] corr-pred :pred} corr]
      ;; the bucket table only depends on this query's own conditions
      (let [buckets (per-execution ctx cache-key #(bucketize inner (base) ctx))
            k (hash-key outer [] ctx)]
        (cond->> (if-some [found (when (some? k) (.get ^java.util.HashMap buckets k))] (vec found) [])
          corr-pred (filterv #(true? (corr-pred % ctx)))))
      (base))))

(defn- run-select
  "executes a select plan, returning the output rows"
  [db {:keys [outs grouped having order-keys distinct distinct-on] :as plan} ctx]
  (let [lim (row-count (:limit plan) ctx "2201W" "LIMIT")
        off (row-count (:offset plan) ctx "2201X" "OFFSET")
        page #(cond->> % off (drop off) lim (take lim))
        rows (cond->> (filtered-rows db plan ctx)
               grouped (group-rows plan ctx)
               having (filterv #(true? (having % ctx)))
               (seq (:windows plan)) (apply-windows (:windows plan) ctx)
               true (sort-rows order-keys ctx)
               distinct-on (distinct-by (fn [r] (mapv #(index-key (% r ctx)) distinct-on))))]
    (if distinct
      ;; distinct compares output values; sorting first keeps the requested order
      (vec (page (distinct-by #(mapv index-key %) (output-values outs rows ctx))))
      (output-values outs (page rows) ctx))))

(defn- query-types
  [plan]
  (mapv #(let [t (:type %)] (if (= t :unknown) :text t)) (:outs plan)))

(defn- references-name?
  "whether a query reads a FROM item called n anywhere"
  [q n]
  (boolean (some (fn [node]
                   (and (map? node) (contains? node :items)
                        (some #(= n (:table %)) (cons (:from node) (map :item (:joins node))))))
                 (tree-seq coll? seq q))))

(defn- plan-cte
  [db {:keys [name columns recursive query]}]
  (let [flag (volatile! false)
        named (fn [plan]
                (let [labels (mapv :label (:outs plan))]
                  (when (> (count columns) (count labels))
                    (err/throw! "42P10" "WITH query \"%s\" has %d columns available but %d columns specified"
                                name (count labels) (count columns)))
                  (into (vec columns) (drop (count columns) labels))))
        plan-in (fn [q]
                  ;; a WITH query sees the same outer queries as the query it belongs to
                  (binding [*correlated* (cons flag (rest *correlated*))]
                    (plan-query db q)))
        self-ref? (and recursive (:set-op query) (references-name? (:right query) name))
        cte (if self-ref?
              (let [_ (when-not (= :union (:set-op query))
                        (err/throw! "42P19" "recursive query \"%s\" does not have the form non-recursive-term UNION [ALL] recursive-term" name))
                    base (plan-in (:left query))
                    k (Object.)
                    ;; postgres reports no source table for recursive query columns
                    shape {:columns (named base) :types (query-types base) :tables (mapv (constantly nil) (:outs base))}
                    step (binding [*ctes* (assoc *ctes* name (assoc shape :worktable k))]
                           (plan-in (:right query)))]
                (when (not= (count (:outs base)) (count (:outs step)))
                  (err/throw! "42601" "each UNION query must have the same number of columns"))
                (assoc shape :recursive {:base base :step step :all (:all query) :key k}))
              (let [plan (plan-in query)]
                {:plan plan :columns (named plan) :types (query-types plan) :tables (mapv :table (:outs plan))}))]
    (when @flag
      (some-> (first *correlated*) (vreset! true)))
    (assoc cte :correlated @flag :key (Object.))))

(def ^:dynamic *dml-ctes*
  "data-modifying WITH queries the statement already ran, by name: their RETURNING
  shape, with rows waiting in the execution's cache under :key. nil until a
  statement with data-modifying WITH queries runs them"
  nil)

(defn- dml-cte
  [{cte-name :name}]
  (or (get *dml-ctes* cte-name)
      (err/throw! "0A000" "WITH clause containing a data-modifying statement must be at the top level")))

(defn- with-ctes
  "runs f with the WITH queries of q visible by name"
  [db q f]
  (if-let [items (seq (:with q))]
    (binding [*ctes* *ctes*]
      (doseq [item items]
        (set! *ctes* (assoc *ctes* (:name item) (if (:dml item) (dml-cte item) (plan-cte db item)))))
      (f))
    (f)))

(defn- conform-row
  [row from to]
  (mapv conform row from to))

(defn- run-recursive
  [db {:keys [base step all key]} types ctx]
  (let [row-key #(mapv index-key %)
        base-rows (cond->> (mapv #(conform-row % (query-types base) types) (run-query db base ctx))
                    (not all) (distinct-by row-key))]
    (loop [acc base-rows
           seen (when-not all (set (map row-key base-rows)))
           working base-rows]
      (if (empty? working)
        acc
        (let [found (mapv #(conform-row % (query-types step) types)
                          (run-query db step (assoc-in ctx [:worktables key] working)))
              found (if all found (distinct-by row-key (remove #(seen (row-key %)) found)))]
          (recur (into acc found) (when-not all (into seen (map row-key found))) found))))))

(defn- cte-rows
  [db {:keys [plan recursive types correlated key]} ctx]
  (let [compute #(if recursive (run-recursive db recursive types ctx) (run-query db plan ctx))]
    (if correlated (compute) (per-execution ctx key compute))))

(defn- set-order-key
  "ORDER BY of a set operation names output columns, by name or position"
  [outs {:keys [expr asc nulls]}]
  (let [n (ordinal expr)
        idx (cond
              n (if (<= 1 n (count outs))
                  (dec n)
                  (err/throw! "42P10" "ORDER BY position %d is not in select list" n))
              (and (= :col (first expr)) (nil? (second expr)))
              (or (first (keep-indexed (fn [i o] (when (= (nth expr 2) (:label o)) i)) outs))
                  (err/throw! "42703" "column \"%s\" does not exist" (nth expr 2)))
              (= :col (first expr)) (err/throw! "42P01" "missing FROM-clause entry for table \"%s\"" (second expr))
              :else (err/throw! "0A000" "invalid UNION/INTERSECT/EXCEPT ORDER BY clause"))]
    {:f (fn [row _] (nth row idx))
     :cmp (comparator-for (:type (nth outs idx)))
     :asc asc
     :nulls-first (if nulls (= nulls :first) (not asc))}))

(defn- plan-set
  [db {:keys [set-op all left right order-by limit offset]}]
  (let [lp (plan-query db left)
        rp (plan-query db right)
        what (str/upper-case (name set-op))
        _ (when (not= (count (:outs lp)) (count (:outs rp)))
            (err/throw! "42601" "each %s query must have the same number of columns" what))
        types (mapv (fn [a b] (common-type what [(:type a) (:type b)])) (:outs lp) (:outs rp))
        outs (mapv (fn [o t] {:label (:label o) :table nil :type t}) (:outs lp) types)]
    {:set-op set-op
     :all all
     :left lp
     :right rp
     :outs outs
     :order-keys (mapv #(set-order-key outs %) order-by)
     :limit (some->> limit (compile-expr []))
     :offset (some->> offset (compile-expr []))}))

(defn- multiset
  "keeps or drops rows of l by how many matching rows r still has"
  [keep? l r row-key]
  (let [counts (java.util.HashMap. ^java.util.Map (frequencies (map row-key r)))]
    (filterv (fn [row]
               (let [k (row-key row)
                     n (or (.get counts k) 0)]
                 (when (pos? n) (.put counts k (dec n)))
                 (if keep? (pos? n) (not (pos? n)))))
             l)))

(defn- run-set
  [db {:keys [set-op all left right outs order-keys] :as plan} ctx]
  (let [types (mapv :type outs)
        side (fn [p] (let [from (mapv :type (:outs p))]
                       (mapv #(conform-row % from types) (run-query db p ctx))))
        l (side left)
        r (side right)
        row-key #(mapv index-key %)
        rows (case set-op
               :union (if all (into l r) (distinct-by row-key (concat l r)))
               :intersect (if all
                            (multiset true l r row-key)
                            (let [rs (set (map row-key r))] (distinct-by row-key (filter #(rs (row-key %)) l))))
               :except (if all
                         (multiset false l r row-key)
                         (let [rs (set (map row-key r))] (distinct-by row-key (remove #(rs (row-key %)) l)))))
        lim (row-count (:limit plan) ctx "2201W" "LIMIT")
        off (row-count (:offset plan) ctx "2201X" "OFFSET")]
    (vec (cond->> (sort-rows order-keys ctx rows) off (drop off) lim (take lim)))))

(defn- plan-values
  [_db {:keys [values]}]
  (let [width (count (first values))
        _ (when-not (every? #(= width (count %)) values)
            (err/throw! "42601" "VALUES lists must all be the same length"))
        compiled (mapv (fn [r] (mapv #(compile-expr [] %) r)) values)
        types (mapv (fn [i] (common-type "VALUES" (map #(:type (nth % i)) compiled))) (range width))]
    {:values (mapv #(mapv :f %) compiled)
     :row-types (mapv #(mapv :type %) compiled)
     :outs (mapv (fn [i t] {:label (str "column" (inc i)) :table nil :type t}) (range) types)}))

(defn- run-values
  [{:keys [values row-types outs]} ctx]
  (let [types (mapv :type outs)]
    (mapv (fn [fs ts] (conform-row (mapv #(% [] ctx) fs) ts types)) values row-types)))

(defn- plan-srf
  "unnest over one or more arrays, zipped to the longest. outer columns resolve
  through the enclosing LATERAL scope"
  [{:keys [args ordinality]}]
  (let [xs (mapv #(compile-expr [] %) args)]
    (doseq [{t :type} xs]
      (when-not (or (types/array-elem t) (#{:dynamic :unknown} t))
        (err/throw! "42883" "function unnest(%s) does not exist" (types/type-name t))))
    {:srf {:fs (mapv :f xs) :ordinality ordinality}
     :outs (cond-> (mapv (fn [{t :type}] {:label "unnest" :table nil :type (or (types/array-elem t) :dynamic)}) xs)
             ordinality (conj {:label "ordinality" :table nil :type :int8}))}))

(defn- run-srf
  [{{:keys [fs ordinality]} :srf} ctx]
  (let [elems (mapv #(if-let [a (% [] ctx)] (vec (flatten a)) []) fs)
        n (reduce max 0 (map count elems))]
    (mapv (fn [i] (cond-> (mapv #(get % i) elems) ordinality (conj (long (inc i)))))
          (range n))))

(defn- srf-call?
  [ast]
  (and (vector? ast) (= :fn (first ast)) (= "unnest" (second ast))))

(defn- lift-srfs
  "a select list calling unnest reads like a LATERAL join to the zipped arrays,
  so each source row repeats once per element"
  [{:keys [items from joins] :as q}]
  (let [calls (volatile! [])
        lift (fn lift [ast]
               (cond
                 (srf-call? ast) (let [[_ _ args] ast]
                                   (when-not (= 1 (count args))
                                     (err/throw! "42883" "function unnest(%s) does not exist" (str/join ", " (repeat (count args) "anyarray"))))
                                   (vswap! calls conj (first args))
                                   [:col "__srf" (str "srf_" (dec (count @calls)))])
                 (map? ast) ast
                 (vector? ast) (mapv lift ast)
                 :else ast))
        label (fn [ast] (loop [a ast] (cond (srf-call? a) "unnest" (and (vector? a) (= :cast (first a))) (recur (second a)) :else nil)))
        items (mapv (fn [{:keys [expr alias] :as item}]
                      (if (= :expr (:kind item))
                        (let [lifted (lift expr)]
                          (assoc item :expr lifted :alias (or alias (when (not= lifted expr) (label expr)))))
                        item))
                    items)]
    (if (empty? @calls)
      q
      (do
        (when (or (seq (:group-by q)) (:having q) (some #(contains-aggregate? (:expr %)) items) (some #(contains-window? (:expr %)) items))
          (err/unsupported "set returning functions with aggregates or window functions"))
        ;; hidden keeps the lifted columns out of *
        (let [item {:alias "__srf" :columns (mapv #(str "srf_" %) (range (count @calls))) :lateral true :hidden true
                    :subquery {:srf {:args @calls :ordinality false}}}]
          (if from
            (assoc q :items items :joins (conj (vec joins) {:kind :cross :item item}))
            (assoc q :items items :from item)))))))

(defn- plan-query
  [db q]
  (with-ctes db q #(cond
                     (:srf q) (plan-srf (:srf q))
                     (:set-op q) (plan-set db q)
                     (:values q) (plan-values db q)
                     :else (plan-select db (lift-srfs q)))))

(defn- run-query
  [db plan ctx]
  (cond
    (:srf plan) (run-srf plan ctx)
    (:set-op plan) (run-set db plan ctx)
    (:values plan) (run-values plan ctx)
    :else (run-select db plan ctx)))

(defn- select
  [db stmt ctx]
  (let [plan (cached-plan [stmt (schemas db stmt) (:param-types ctx)] ctx #(plan-query db stmt))]
    {:db db :result-set (result-set* (:outs plan) (run-query db plan ctx))}))

(defn- with-foreign-keys
  [res ctx]
  (-> res
      (update :db enforce-foreign-keys (:changes res) ctx)
      (dissoc :changes)))

;; merging concurrent transactions

(defn- conflict!
  []
  (err/throw! "40001" "could not serialize access due to concurrent update"))

(defn- merge-table
  "mine's row changes since base applied on top of theirs. rows are shared between
  versions, so a row neither side touched is the same object in all three"
  [b m t]
  (let [base-rows (:rows b)
        n (count base-rows)
        my-rows (:rows m)
        their-rows (:rows t)]
    (when-not (and (= (:schema-key b) (:schema-key m) (:schema-key t))
                   (= (:columns b) (:columns m) (:columns t))
                   (= (map :name (:checks b)) (map :name (:checks m)) (map :name (:checks t)))
                   (= (map :name (:fks b)) (map :name (:fks m)) (map :name (:fks t)))
                   (<= n (count my-rows))
                   (<= n (count their-rows)))
      (conflict!))
    (let [rows (loop [i 0 acc (transient their-rows)]
                 (if (< i n)
                   (let [br (nth base-rows i) mr (nth my-rows i)]
                     (if (identical? br mr)
                       (recur (inc i) acc)
                       (if (identical? br (nth their-rows i))
                         (recur (inc i) (assoc! acc i mr))
                         (conflict!))))
                   (persistent! acc)))
          rows (into rows (subvec my-rows n))]
      (assoc t :rows rows :uniques (index-rows (mapv #(assoc % :index {}) (:uniques t)) rows 0)))))

(defn merge-db
  "applies the changes a transaction made since base onto theirs, the db committed since.
  conflicting changes to one row or one table's definition raise a serialization failure"
  [base mine theirs]
  (if (identical? base theirs)
    mine
    (let [pick (fn [b m t] (cond (identical? b m) t (identical? b t) m (= m t) m :else (conflict!)))
          tb (:tables base) tm (:tables mine) tt (:tables theirs)
          names (distinct (concat (keys tb) (keys tm) (keys tt)))
          mine-changed (set (remove #(identical? (get tb %) (get tm %)) names))
          theirs-changed (set (remove #(identical? (get tb %) (get tt %)) names))
          tables (reduce (fn [acc n]
                           (let [b (get tb n) m (get tm n) t (get tt n)
                                 merged (cond
                                          (not (mine-changed n)) t
                                          (not (theirs-changed n)) m
                                          (or (nil? b) (nil? m) (nil? t)) (conflict!)
                                          :else (merge-table b m t))]
                             (if merged (assoc acc n merged) (dissoc acc n))))
                         {}
                         names)
          db (assoc theirs
                    :tables tables
                    :sequences (pick (:sequences base) (:sequences mine) (:sequences theirs))
                    :indexes (pick (:indexes base) (:indexes mine) (:indexes theirs))
                    :types (pick (:types base) (:types mine) (:types theirs))
                    :views (pick (:views base) (:views mine) (:views theirs)))
          ;; a foreign key between a table one side changed and a table the other changed is rechecked
          linked (for [[child t] tables fk (:fks t)
                       :let [parent (:ref-table fk)]
                       :when (or (and (mine-changed child) (theirs-changed parent))
                                 (and (theirs-changed child) (mine-changed parent))
                                 (and (mine-changed child) (theirs-changed child)))]
                   child)]
      (doseq [child (distinct linked)]
        (check-references db [{:table child :added (remove nil? (get-in tables [child :rows]))}]))
      db)))

;; alter table

(defn- rebuild-table
  "recomputes everything derived from a table's columns after ALTER TABLE: positions,
  unique indexes, foreign keys on both sides, compiled checks and the schema key"
  [db t]
  (let [table-name (:name t)
        col-index (zipmap (map :name (:columns t)) (range))
        t (assoc t :col-index col-index)
        scope (table-scope t table-name)
        uniques (mapv (fn [u]
                        (index-all (if-let [idx-def (and (:index-only u) (get-in db [:indexes (:name u)]))]
                                     (unique-from-index t idx-def)
                                     (assoc u :idxs (mapv col-index (:columns u))))
                                   (:rows t)))
                      (:uniques t))
        fks (mapv (fn [fk]
                    (cond-> (assoc fk :idxs (mapv col-index (:columns fk)))
                      (= table-name (:ref-table fk)) (assoc :ref-idxs (mapv col-index (:ref-columns fk)))))
                  (:fks t))
        checks (mapv #(assoc % :f (:f (compile-expr scope (:expr %)))) (:checks t))
        t (assoc t :uniques uniques :fks fks :checks checks :schema-key (schema-key table-name (:columns t) uniques))]
    (-> db
        (update :tables update-vals
                (fn [other]
                  (update other :fks (fn [fks] (mapv #(cond-> % (= table-name (:ref-table %)) (assoc :ref-idxs (mapv col-index (:ref-columns %)))) fks)))))
        (assoc-in [:tables table-name] t))))

(defn- column-position
  [t col-name]
  (or (get (:col-index t) col-name)
      (err/throw! "42703" "column \"%s\" of relation \"%s\" does not exist" col-name (:name t))))

(defn- nulls-in
  "fails when an existing row holds null in the column at i"
  [t i col-name]
  (when (some #(and % (nil? (nth % i))) (:rows t))
    (err/throw! "23502" "column \"%s\" of relation \"%s\" contains null values" col-name (:name t))))

(defn- reads-column?
  [ast col-name]
  (boolean (some #(and (vector? %) (= :col (first %)) (= col-name (nth % 2 nil))) (tree-seq coll? seq ast))))

(defn- rename-in-ast
  [ast from to]
  (walk/postwalk #(if (and (vector? %) (= :col (first %)) (= from (nth % 2 nil))) (assoc % 2 to) %) ast))

(defn- add-constraint
  [db t c ctx]
  (let [table-name (:name t)
        names (set (concat (map :name (:uniques t)) (map :name (:fks t)) (map :name (:checks t))))
        ;; columns keep their CREATE TABLE constraint clauses, which must not be applied again
        bare (mapv #(dissoc % :references :checks :primary-key :unique) (:columns t))]
    (when (:name c)
      (cond
        ;; unique constraints are indexes, which share the relation namespace
        (and (#{:primary-key :unique} (:type c)) (relation-exists? db (sibling table-name (:name c))))
        (err/throw! "42P07" "relation \"%s\" already exists" (:name c))
        (names (:name c))
        (err/throw! "42710" "constraint \"%s\" for relation \"%s\" already exists" (:name c) table-name)))
    (case (:type c)
      (:primary-key :unique)
      (let [[u] (unique-constraints table-name [] [c])
            _ (when (and (:primary u) (some :primary (:uniques t)))
                (err/throw! "42P16" "multiple primary keys for table \"%s\" are not allowed" table-name))
            _ (doseq [col-name (:columns u)]
                (when-not (get (:col-index t) col-name)
                  (err/throw! "42703" "column \"%s\" named in key does not exist" col-name)))
            pk (set (when (:primary u) (:columns u)))
            _ (doseq [col-name pk] (nulls-in t (get (:col-index t) col-name) col-name))]
        (rebuild-table db (-> t
                              (update :columns (fn [cols] (mapv #(cond-> % (pk (:name %)) (assoc :not-null true)) cols)))
                              (update :uniques conj (assoc u :index {})))))

      :foreign-key
      (let [[fk] (foreign-keys db table-name bare (:col-index t) (:uniques t) [c])
            db (rebuild-table db (update t :fks conj fk))]
        (check-references db [{:table table-name :added (remove nil? (:rows t))}])
        db)

      :check
      (let [[chk] (check-constraints table-name bare [c])]
        (doseq [row (:rows t) :when row]
          (when (false? ((:f chk) row ctx))
            (err/throw! "23514" "check constraint \"%s\" of relation \"%s\" is violated by some row" (:name chk) table-name)))
        (rebuild-table db (update t :checks conj chk))))))

(defn- add-column
  [db t {:keys [column if-not-exists]} ctx]
  (let [table-name (:name t)
        col-name (:name column)]
    (if (get (:col-index t) col-name)
      (if if-not-exists
        db
        (err/throw! "42701" "column \"%s\" of relation \"%s\" already exists" col-name table-name))
      (let [_ (check-type db (:type column))
            _ (when (some-> (:default column) contains-subquery?)
                (err/throw! "0A000" "cannot use subquery in DEFAULT expression"))
            sq (when (or (:serial column) (:identity column))
                 (let [base (str table-name "_" col-name "_seq")]
                   (make-sequence (first (remove #(relation-exists? db %) (cons base (map #(str base %) (iterate inc 1)))))
                                  {:type (case (:type column) :int2 "smallint" :int4 "integer" "bigint")}
                                  [table-name col-name])))
            db (cond-> db sq (assoc-in [:sequences (:name sq)] sq))
            col (cond-> (dissoc column :primary-key :unique :references :checks)
                  sq (assoc :sequence (:name sq))
                  (:primary-key column) (assoc :not-null true))
            dflt (some->> (:default col) (compile-expr []))
            ;; existing rows get the default, evaluated once per row like postgres
            ctx (assoc ctx :db db)
            rows (mapv (fn [row]
                         (when row
                           (let [v (default-value col dflt ctx)]
                             (when (and (nil? v) (:not-null col))
                               (err/throw! "23502" "column \"%s\" of relation \"%s\" contains null values" col-name table-name))
                             (conj row v))))
                       (:rows t))
            db (rebuild-table db (-> t (update :columns conj col) (assoc :rows rows)))
            constraints (concat (when (:primary-key column) [{:type :primary-key :columns [col-name]}])
                                (when (:unique column) [{:type :unique :columns [col-name]}])
                                (for [r (:references column)] (assoc r :type :foreign-key :columns [col-name]))
                                (for [k (:checks column)] (assoc k :type :check :col col-name)))]
        (reduce (fn [db c] (add-constraint db (get-in db [:tables table-name]) c ctx)) db constraints)))))

(defn- drop-column
  [db t {col-name :column :keys [if-exists cascade]}]
  (if-not (get (:col-index t) col-name)
    (if if-exists
      db
      (err/throw! "42703" "column \"%s\" of relation \"%s\" does not exist" col-name (:name t)))
    (let [table-name (:name t)
          i (get (:col-index t) col-name)
          index-uses? (fn [idx-def]
                        (or (some #(= col-name (:column %)) (:elements idx-def))
                            (some #(reads-column? % col-name) (cons (:where idx-def) (keep :expr (:elements idx-def))))))
          dropped-indexes (set (for [[n d] (:indexes db) :when (and (= table-name (:table d)) (index-uses? d))] n))
          dropped-uniques (set (for [u (:uniques t) :when (or (some #{col-name} (:columns u)) (dropped-indexes (:name u)))] (:name u)))
          depends? #(and (= table-name (:ref-table %)) (some #{col-name} (:ref-columns %)))
          dependents (for [[_ other] (:tables db) fk (:fks other) :when (depends? fk)] fk)
          _ (when (and (seq dependents) (not cascade))
              (err/throw! "2BP01" "cannot drop column %s of table %s because other objects depend on it" col-name table-name))
          cut (fn [v] (into (subvec v 0 i) (subvec v (inc i))))
          t (-> t
                (update :columns cut)
                (update :rows #(mapv (fn [row] (some-> row cut)) %))
                (update :uniques (fn [us] (filterv #(not (dropped-uniques (:name %))) us)))
                (update :fks (fn [fks] (filterv #(not (or (some #{col-name} (:columns %)) (depends? %))) fks)))
                (update :checks (fn [cs] (filterv #(not (reads-column? (:expr %) col-name)) cs))))
          db (-> db
                 (update :tables update-vals (fn [other] (update other :fks (fn [fks] (filterv #(not (depends? %)) fks)))))
                 (update :indexes #(apply dissoc % dropped-indexes))
                 (update :sequences (fn [sqs] (into {} (remove #(= [table-name col-name] (:owned-by (val %)))) sqs))))]
      (rebuild-table db t))))

(defn- rename-column
  [db t {:keys [from to]}]
  (column-position t from)
  (when (get (:col-index t) to)
    (err/throw! "42701" "column \"%s\" of relation \"%s\" already exists" to (:name t)))
  (let [table-name (:name t)
        ren #(if (= from %) to %)
        ref-ren (fn [fks] (mapv #(cond-> % (= table-name (:ref-table %)) (update :ref-columns (partial mapv ren))) fks))
        t (-> t
              (update :columns (fn [cols] (mapv #(update % :name ren) cols)))
              (update :uniques (fn [us] (mapv #(cond-> % (:columns %) (update :columns (partial mapv ren))) us)))
              (update :fks (fn [fks] (ref-ren (mapv #(update % :columns (partial mapv ren)) fks))))
              (update :checks (fn [cs] (mapv #(update % :expr rename-in-ast from to) cs))))
        db (-> db
               (update :tables update-vals #(update % :fks ref-ren))
               (update :indexes update-vals
                       (fn [d]
                         (if (= table-name (:table d))
                           (-> d
                               (update :elements (fn [es] (mapv #(cond-> % (:column %) (update :column ren) (:expr %) (update :expr rename-in-ast from to)) es)))
                               (update :where #(some-> % (rename-in-ast from to))))
                           d)))
               (update :sequences update-vals #(cond-> % (= [table-name from] (:owned-by %)) (assoc :owned-by [table-name to]))))]
    (rebuild-table db t)))

(defn- rename-table
  [db t {:keys [to]}]
  (when (relation-exists? db to)
    (err/throw! "42P07" "relation \"%s\" already exists" to))
  (let [from (:name t)
        ren #(if (= from %) to %)
        ref-ren (fn [fks] (mapv #(update % :ref-table ren) fks))]
    (rebuild-table (-> db
                       (update :tables dissoc from)
                       (update :tables update-vals #(update % :fks ref-ren))
                       (update :indexes update-vals #(update % :table ren))
                       (update :sequences update-vals #(cond-> % (= from (first (:owned-by %))) (assoc-in [:owned-by 0] to)))
                       ;; views keep reading the table under its old name as an alias
                       (update :views update-vals
                               (fn [v]
                                 (-> v
                                     (update :depends #(mapv ren %))
                                     (update :query (fn [q]
                                                      (walk/postwalk #(if (and (map? %) (= from (:table %)) (not (contains? % :kind)) (not (contains? % :op)))
                                                                        (assoc % :table to :alias (or (:alias %) (names/bare from)))
                                                                        %)
                                                                     q)))))))
                   (-> t (assoc :name to) (update :fks ref-ren)))))

(defn- alter-column-type
  [db t {col-name :column :keys [type args using]} ctx]
  (let [i (column-position t col-name)
        col (nth (:columns t) i)
        _ (check-type db type)
        new-col (assoc col :type type :args args)
        convert (if using
                  (let [x (compile-expr (table-scope t (:name t)) using)]
                    (fn [row] (assign new-col x ctx row)))
                  (do (when-not (types/assignable? (:type col) type)
                        (err/throw! "42804" "column \"%s\" cannot be cast automatically to type %s" col-name (types/type-name type)))
                      (fn [row] (types/coerce (nth row i) type args))))]
    (rebuild-table db (-> t
                          (assoc :rows (mapv #(when % (assoc % i (convert %))) (:rows t)))
                          (assoc-in [:columns i] new-col)))))

(defn- set-default
  [db t {col-name :column dflt :default} ctx]
  (let [i (column-position t col-name)
        col (nth (:columns t) i)]
    (when dflt
      (when (contains-subquery? dflt)
        (err/throw! "0A000" "cannot use subquery in DEFAULT expression"))
      (let [x (compile-expr [] dflt)]
        (when-not (types/assignable? (:type x) (:type col))
          (err/throw! "42804" "column \"%s\" is of type %s but default expression is of type %s"
                      col-name (types/type-name (:type col)) (types/type-name (:type x))))
        ;; an untyped literal is converted now, so a bad one fails here
        (when (= :unknown (:type x))
          (types/coerce ((:f x) [] ctx) (:type col) (:args col)))))
    ;; a new default replaces a serial column's sequence
    (rebuild-table db (assoc-in t [:columns i] (-> col (assoc :default dflt) (dissoc :sequence))))))

(defn- set-not-null
  [db t {col-name :column :keys [not-null]}]
  (let [i (column-position t col-name)]
    (if not-null
      (nulls-in t i col-name)
      (when (some #(and (:primary %) (some #{col-name} (:columns %))) (:uniques t))
        (err/throw! "42P16" "column \"%s\" is in a primary key" col-name)))
    (rebuild-table db (assoc-in t [:columns i :not-null] not-null))))

(defn- drop-constraint
  [db t {c-name :name :keys [if-exists cascade]}]
  (let [table-name (:name t)
        u (some #(when (and (= c-name (:name %)) (not (:index-only %))) %) (:uniques t))]
    (cond
      u (let [depends? #(and (= table-name (:ref-table %)) (= (set (:ref-columns %)) (set (:columns u))))
              dependents (for [[_ other] (:tables db) fk (:fks other) :when (depends? fk)] fk)]
          (when (and (seq dependents) (not cascade))
            (err/throw! "2BP01" "cannot drop constraint %s on table %s because other objects depend on it" c-name table-name))
          (rebuild-table (update db :tables update-vals (fn [other] (update other :fks #(filterv (complement depends?) %))))
                         (-> t
                             (update :uniques (fn [us] (filterv #(not= c-name (:name %)) us)))
                             (update :fks #(filterv (complement depends?) %)))))
      (some #(= c-name (:name %)) (:fks t)) (rebuild-table db (update t :fks (fn [fks] (filterv #(not= c-name (:name %)) fks))))
      (some #(= c-name (:name %)) (:checks t)) (rebuild-table db (update t :checks (fn [cs] (filterv #(not= c-name (:name %)) cs))))
      if-exists db
      :else (err/throw! "42704" "constraint \"%s\" of relation \"%s\" does not exist" c-name table-name))))

(defn- rename-constraint
  [db t {:keys [from to]}]
  (let [table-name (:name t)
        named? #(= from (:name %))
        u (some #(when (and (named? %) (not (:index-only %))) %) (:uniques t))
        taken? (or (some #(= to (:name %)) (concat (:uniques t) (:fks t) (:checks t)))
                   (and u (relation-exists? db (sibling (:name t) to))))]
    (cond
      (not (or u (some named? (:fks t)) (some named? (:checks t))))
      (err/throw! "42704" "constraint \"%s\" for table \"%s\" does not exist" from table-name)

      taken? (if u
               (err/throw! "42P07" "relation \"%s\" already exists" to)
               (err/throw! "42710" "constraint \"%s\" for relation \"%s\" already exists" to table-name))

      :else (let [rename (fn [cs] (mapv #(if (named? %) (assoc % :name to) %) cs))]
              (rebuild-table db (-> t (update :uniques rename) (update :fks rename) (update :checks rename)))))))

(defn- alter-table
  [db {:keys [table if-exists actions]} ctx]
  (if (and if-exists (not (get-in db [:tables table])))
    {:db db :update-count 0}
    (do (find-table db table)
        {:db (first (reduce (fn [[db table-name] {:keys [action] :as a}]
                              (let [t (find-table db table-name)]
                                [(case action
                                   :add-column (add-column db t a ctx)
                                   :add-constraint (add-constraint db t (:constraint a) ctx)
                                   :drop-column (drop-column db t a)
                                   :drop-constraint (drop-constraint db t a)
                                   :rename-column (rename-column db t a)
                                   :rename-constraint (rename-constraint db t a)
                                   :rename-table (rename-table db t a)
                                   :alter-type (alter-column-type db t a ctx)
                                   :set-default (set-default db t a ctx)
                                   :not-null (set-not-null db t a))
                                 (if (= action :rename-table) (:to a) table-name)]))
                            [db table]
                            actions))
         :update-count 0})))

(defn- rename-enum-value
  [db {type-name :name :keys [from to]}]
  (let [{:keys [labels positions]} (or (get-in db [:types type-name])
                                       (err/throw! "42704" "type \"%s\" does not exist" type-name))]
    (when-not (contains? positions from)
      (err/throw! "22023" "\"%s\" is not an existing enum label" from))
    (when (contains? positions to)
      (err/throw! "42710" "enum label \"%s\" already exists" to))
    (let [db (assoc-in db [:types type-name] (enum-def (mapv #(if (= from %) to %) labels)))
          swap-label #(if (= from %) to %)
          enum? (fn [t] (= type-name (types/enum-name (or (types/array-elem t) t))))
          tables (for [[_ t] (:tables db) :when (some (comp enum? :type) (:columns t))] t)]
      {:db (reduce (fn [db t]
                     (let [idxs (keep-indexed (fn [i c] (when (enum? (:type c)) i)) (:columns t))
                           fix-row (fn [row]
                                     (when row
                                       (reduce (fn [r i] (update r i #(cond (vector? %) (mapv swap-label %) :else (swap-label %))))
                                               row idxs)))]
                       (rebuild-table db (update t :rows #(mapv fix-row %)))))
                   db
                   tables)
       :update-count 0})))

(defn- view-depends
  "relations a view's query reads"
  [db query]
  (vec (filter #(or (get-in db [:tables %]) (get-in db [:views %])) (referenced-tables query))))

(defn- query-column-names
  "names for a query's output columns: the given list first, then the query's labels"
  [names outs too-many]
  (when (> (count names) (count outs))
    (err/throw! "42601" too-many))
  (let [cols (vec (concat names (drop (count names) (map :label outs))))]
    (when-let [dup (first (for [[n c] (frequencies cols) :when (> c 1)] n))]
      (err/throw! "42701" "column \"%s\" specified more than once" dup))
    cols))

(defn- create-view
  [db {view-name :name :keys [replace columns query]}]
  (let [existing (get-in db [:views view-name])]
    (when (and (relation-exists? db view-name) (not (and replace existing)))
      (err/throw! "42P07" "relation \"%s\" already exists" view-name))
    (let [plan (plan-query db query)
          outs (:outs plan)
          cols (query-column-names columns outs "CREATE VIEW specifies more column names than columns")
          col-types (mapv #(let [t (:type %)] (if (#{:unknown :dynamic} t) :text t)) outs)]
      (when existing
        (when (< (count cols) (count (:columns existing)))
          (err/throw! "42P16" "cannot drop columns from view"))
        (doseq [[old new old-t new-t] (map vector (:columns existing) cols (:types existing) col-types)]
          (when (not= old new)
            (err/throw! "42P16" "cannot change name of view column \"%s\" to \"%s\"" old new))
          (when (not= old-t new-t)
            (err/throw! "42P16" "cannot change data type of view column \"%s\" from %s to %s"
                        old (types/type-name old-t) (types/type-name new-t)))))
      {:db (assoc-in db [:views view-name] {:name view-name :query query :columns cols :types col-types
                                            :depends (view-depends db query)})
       :update-count 0})))

(defn- drop-view
  [db {:keys [tables if-exists cascade]}]
  (doseq [n tables]
    (cond
      (get-in db [:views n]) nil
      (get-in db [:tables n]) (err/throw! "42809" "\"%s\" is not a view" n)
      (not if-exists) (err/throw! "42P01" "view \"%s\" does not exist" n)))
  (let [names (filter #(get-in db [:views %]) tables)
        db (drop-dependent-views db names cascade)]
    {:db (update db :views #(apply dissoc % names)) :update-count 0}))

(defn- create-table-as
  [db {:keys [table if-not-exists columns query with-data]} ctx]
  (if (and if-not-exists (relation-exists? db table))
    {:db db :update-count 0}
    (let [plan (plan-query db query)
          outs (:outs plan)
          cols (query-column-names columns outs "too many column names were specified")
          col-defs (mapv (fn [n o] {:name n :type (if (#{:unknown :dynamic} (:type o)) :text (:type o))}) cols outs)
          {db :db} (create-table db {:table table :columns col-defs :constraints []})
          rows (if with-data
                 (mapv #(conform-row % (mapv :type outs) (mapv :type col-defs)) (run-query db plan ctx))
                 [])]
      {:db (assoc-in db [:tables table :rows] rows)
       :update-count (count rows)})))

(defn- qualify-tables
  "q with each table or view it reads named by its key, so a view keeps reading
  the same relations whatever the search_path is when it runs"
  [db q]
  (let [ctes (set (for [node (tree-seq coll? seq q) :when (map? node) w (:with node)] (:name w)))]
    (walk/postwalk #(if (and (map? %) (string? (:table %)) (contains? % :alias) (not (contains? % :kind)) (not (contains? % :op))
                             (not (ctes (:table %))))
                      (if-let [k (names/lookup db [:tables :views] (:table %))]
                        (assoc % :table k :alias (or (:alias %) (names/bare (:table %))))
                        %)
                      %)
                   q)))

(defn- resolve-stmt
  "stmt with the objects it names resolved to their keys. DML keeps the statement
  as written in :orig, which its plan is cached under"
  [db stmt]
  (let [rel #(names/resolve-name db [:tables :views] %)
        create #(names/creation-name db %)
        in (fn [kind] (fn [ns] (mapv #(names/resolve-name db [kind] %) ns)))
        ;; a table may reference itself before it exists
        fk-ref (fn [self c]
                 (cond-> c
                   (:ref-table c) (update :ref-table #(or (names/lookup db [:tables] %)
                                                          (when (= self %) self)
                                                          ;; unqualified, it is the new table only if the path reaches its schema
                                                          (when (and (= (names/bare self) %) (some #{(names/schema-of self)} (names/path-schemas db)))
                                                            self)
                                                          %))))
        column (fn [self c]
                 (-> c
                     (update :type #(resolve-type db %))
                     (update :references (fn [rs] (some->> rs (mapv #(fk-ref self %)))))))]
    (case (:op stmt)
      (:insert :update :delete) (assoc stmt :table (rel (:table stmt)) :orig stmt)
      (:drop-table :drop-view :truncate) (update stmt :tables #(mapv rel %))
      :create-table (let [t (create (:table stmt))]
                      (assoc stmt
                             :table t
                             :columns (mapv #(column t %) (:columns stmt))
                             :constraints (mapv #(fk-ref t %) (:constraints stmt))))
      :create-table-as (update stmt :table create)
      (:create-sequence :create-type) (update stmt :name create)
      :create-view (-> stmt (update :name create) (update :query #(qualify-tables db %)))
      :alter-sequence (update stmt :name #(names/resolve-name db [:sequences] %))
      :drop-sequence (update stmt :names (in :sequences))
      (:alter-type :rename-enum-value) (update stmt :name #(names/resolve-name db [:types] %))
      :drop-type (update stmt :names (in :types))
      :drop-index (update stmt :names (in :indexes))
      :create-index (let [t (rel (:table stmt))]
                      (cond-> (assoc stmt :table t)
                        (:name stmt) (update :name #(sibling t %))))
      :alter-table (let [t (rel (:table stmt))]
                     (assoc stmt
                            :table t
                            :actions (mapv (fn [a]
                                             (case (:action a)
                                               :rename-table (update a :to #(sibling t %))
                                               :add-constraint (update a :constraint #(fk-ref t %))
                                               :add-column (update a :column #(column t %))
                                               :alter-type (update a :type #(resolve-type db %))
                                               a))
                                           (:actions stmt))))
      stmt)))

;; schemas

(defn- rekey-db
  "db with relation keys mapped through f and type keys through ft, everywhere
  they are referenced"
  [db f ft]
  (let [retype (fn [t]
                 (let [elem (types/array-elem t)
                       n (types/enum-name (or elem t))]
                   (if n (cond-> (keyword "enum" (ft n)) elem types/array-of) t)))
        rekey (fn [m g] (into {} (map (fn [[k v]] [(f k) (g v)])) m))
        retable (fn [q] (walk/postwalk #(if (and (map? %) (string? (:table %)) (contains? % :alias) (not (contains? % :kind)) (not (contains? % :op)))
                                          (update % :table f)
                                          %)
                                       q))
        db (-> db
               (update :tables rekey (fn [t]
                                       (-> t
                                           (update :name f)
                                           (update :fks (fn [fks] (mapv #(update % :ref-table f) fks)))
                                           (update :uniques (fn [us] (mapv #(cond-> % (:index-only %) (update :name f)) us)))
                                           (update :columns (fn [cs] (mapv #(cond-> (update % :type retype) (:sequence %) (update :sequence f)) cs))))))
               (update :sequences rekey (fn [sq] (cond-> (update sq :name f) (:owned-by sq) (update-in [:owned-by 0] f))))
               (update :indexes rekey (fn [ix] (-> ix (update :name f) (update :table f))))
               (update :views rekey (fn [v] (-> v
                                                (update :name f)
                                                (update :depends #(mapv f %))
                                                (update :query retable)
                                                (update :types #(mapv retype %)))))
               (update :types #(into {} (map (fn [[k v]] [(ft k) v])) %)))]
    (reduce rebuild-table db (vals (:tables db)))))

(defn- check-schema-name
  [s]
  (when (str/starts-with? s "pg_")
    (err/throw! "42939" "unacceptable schema name \"%s\"" s)))

(declare execute*)

(defn- create-schema
  [db {schema :name :keys [if-not-exists elements]} ctx]
  (when (and if-not-exists (seq elements))
    (err/throw! "0A000" "CREATE SCHEMA IF NOT EXISTS cannot include schema elements"))
  (cond
    (and if-not-exists (contains? (:schemas db) schema)) {:db db :update-count 0}
    (contains? (:schemas db) schema) (err/throw! "42P06" "schema \"%s\" already exists" schema)
    :else
    (do (check-schema-name schema)
        ;; elements are created in the new schema, which leads the path while they run
        (binding [names/*search-path* (cons schema names/*search-path*)]
          {:db (reduce (fn [db e]
                         (when-let [other (some-> (or (:table e) (:name e)) names/schema-of)]
                           (when (not= other schema)
                             (err/throw! "42P15" "CREATE specifies a schema (%s) different from the one being created (%s)" other schema)))
                         (:db (execute* db e (assoc ctx :db db))))
                       (update db :schemas conj schema)
                       elements)
           :update-count 0}))))

(defn- drop-schema
  [db {schema-names :names :keys [if-exists cascade]}]
  (doseq [s schema-names]
    (when-not (or if-exists (contains? (:schemas db) s))
      (err/throw! "3F000" "schema \"%s\" does not exist" s)))
  (let [in (fn [db s kind] (filterv #(= s (names/schema-of %)) (keys (get db kind))))
        drop-one (fn [db s]
                   (if-not (contains? (:schemas db) s)
                     db
                     (do (when (and (not cascade) (some #(seq (in db s %)) [:tables :views :sequences :types :indexes]))
                           (err/throw! "2BP01" "cannot drop schema %s because other objects depend on it" s))
                         (as-> db db
                           (:db (drop-view db {:tables (in db s :views) :if-exists true :cascade true}))
                           (:db (drop-table db {:tables (in db s :tables) :if-exists true :cascade true}))
                           (:db (drop-sequence db {:names (in db s :sequences) :if-exists true :cascade true}))
                           (:db (drop-index db {:names (in db s :indexes) :if-exists true}))
                           (:db (drop-type db {:names (in db s :types) :if-exists true :cascade true}))
                           (update db :schemas disj s)))))]
    {:db (reduce drop-one db schema-names) :update-count 0}))

(defn- rename-schema
  [db {from :name :keys [to]}]
  (names/check-schema db from)
  (when (contains? (:schemas db) to)
    (err/throw! "42P06" "schema \"%s\" already exists" to))
  (check-schema-name to)
  (let [f #(if (= from (names/schema-of %)) (names/qualify to (names/bare %)) %)]
    {:db (-> (rekey-db db f f)
             (update :schemas #(-> % (disj from) (conj to))))
     :update-count 0}))

(defn- set-schema
  "ALTER ... SET SCHEMA. a table takes its indexes and owned sequences along"
  [db {:keys [kind name if-exists schema]}]
  (let [kinds ({:table [:tables] :sequence [:sequences] :view [:views] :type [:types]} kind)
        k (names/lookup db kinds name)]
    (if (nil? k)
      (if if-exists
        {:db db :update-count 0}
        (if (= kind :type)
          (err/throw! "42704" "type \"%s\" does not exist" name)
          (err/throw! "42P01" "relation \"%s\" does not exist" name)))
      (do
        (names/check-schema db schema)
        (when (and (= kind :sequence) (:owned-by (get-in db [:sequences k])))
          (err/throw! "0A000" "cannot move an owned sequence into another schema"))
        (if (= schema (names/schema-of k))
          {:db db :update-count 0}
          (let [moved (if (= kind :table)
                        (into #{k} (concat (for [[n sq] (:sequences db) :when (= k (first (:owned-by sq)))] n)
                                           (for [[n ix] (:indexes db) :when (= k (:table ix))] n)))
                        #{k})
                f #(if (moved %) (names/qualify schema (names/bare %)) %)]
            (doseq [m moved]
              (if (= kind :type)
                (when (get-in db [:types (f m)])
                  (err/throw! "42710" "type \"%s\" already exists in schema \"%s\"" (names/bare m) schema))
                (when (relation-exists? db (f m))
                  (err/throw! "42P07" "relation \"%s\" already exists in schema \"%s\"" (names/bare m) schema))))
            {:db (if (= kind :type) (rekey-db db identity f) (rekey-db db f identity))
             :update-count 0}))))))

(defn- show
  [{setting :name}]
  {:result-set {:columns [{:label setting :type :text}]
                :rows [[(names/path-text names/*search-path*)]]}})

(declare execute*)

(defn- run-dml
  "one data-modifying statement, its foreign keys left for the caller to check"
  [db stmt ctx]
  (binding [*plan-db* db
            types/*enums* (:types db)]
    (let [stmt (resolve-stmt db stmt)]
      (case (:op stmt)
        :insert (insert db stmt ctx)
        :update (update-rows db stmt ctx)
        :delete (delete-rows db stmt ctx)))))

(defn- execute-with-dml
  "runs the data-modifying WITH queries in order, then the statement, which reads
  their RETURNING rows. foreign keys are checked once every part has run, as
  postgres checks them at the end of the statement"
  [db stmt ctx]
  (let [[db changes shapes]
        (reduce (fn [[db changes shapes] {cte-name :name columns :columns sub :dml}]
                  (if-not sub
                    [db changes shapes]
                    (let [res (binding [*dml-ctes* shapes]
                                (run-dml db sub (assoc ctx :return-keys nil)))
                          {out :columns rows :rows} (:result-set res)
                          k [::dml cte-name]
                          labels (mapv :label out)]
                      (.put ^java.util.Map (:subquery-cache ctx) k (vec rows))
                      [(:db res)
                       (into changes (:changes res))
                       (assoc shapes cte-name {:columns (into (vec columns) (drop (count columns) labels))
                                               :types (mapv :type out)
                                               :tables (mapv :table out)
                                               :key k})])))
                [db [] {}]
                (:with stmt))
        res (binding [*dml-ctes* shapes]
              (execute* db stmt ctx))]
    (update res :db enforce-foreign-keys changes ctx)))

(defn- execute*
  [db stmt ctx]
  (if (and (nil? *dml-ctes*) (some :dml (:with stmt)))
    (execute-with-dml db stmt ctx)
    (binding [*plan-db* db
              types/*enums* (:types db)]
      (let [stmt (resolve-stmt db stmt)]
        (case (:op stmt)
          :create-table (create-table db stmt)
          :drop-table (drop-table db stmt)
          :insert (with-foreign-keys (insert db stmt ctx) ctx)
          :select (select db stmt ctx)
          :update (with-foreign-keys (update-rows db stmt ctx) ctx)
          :delete (with-foreign-keys (delete-rows db stmt ctx) ctx)
          :truncate (truncate db stmt)
          :create-sequence (create-sequence db stmt)
          :alter-sequence (alter-sequence db stmt)
          :drop-sequence (drop-sequence db stmt)
          :create-index (create-index db stmt)
          :alter-table (alter-table db stmt ctx)
          :create-type (create-type db stmt)
          :alter-type (alter-type db stmt)
          :drop-type (drop-type db stmt)
          :drop-index (drop-index db stmt)
          :rename-enum-value (rename-enum-value db stmt)
          :create-view (create-view db stmt)
          :drop-view (drop-view db stmt)
          :create-table-as (create-table-as db stmt ctx)
          :create-schema (create-schema db stmt ctx)
          :drop-schema (drop-schema db stmt)
          :rename-schema (rename-schema db stmt)
          :set-schema (set-schema db stmt)
          :show (assoc (show stmt) :db db)
          (err/unsupported "statement %s" (:op stmt)))))))

(defn execute
  "runs stmt against db. ctx holds :params (1-based map), :now and :return-keys.
  returns {:db new-db :update-count n :result-set {:columns [...] :rows [...]}}"
  [db stmt ctx]
  ;; ctx stays at 8 keys or fewer, with :outer, so it remains an array map: correlated
  ;; subqueries assoc into it once per outer row
  (let [ctx {:params (update-vals (:params ctx) types/stored-param)
             ;; parameters sent untyped (setObject with Types.OTHER) act like literals
             :param-types (merge (update-vals (:params ctx) types/value-type) (:untyped ctx))
             :now (:now ctx)
             :return-keys (:return-keys ctx)
             :session (:session ctx)
             ;; subqueries read the db as it was when the statement started
             :db db
             :subquery-cache (java.util.HashMap.)}]
    (binding [names/*search-path* (names/session-path (:session ctx))]
      (execute* db stmt ctx))))
