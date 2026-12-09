(ns pg-tester.catalog
  "read only information_schema and pg_catalog relations, computed from the db value
  when a query reads them. objects are keyed schema.name; rows split the key"
  (:require [clojure.string :as str]
            [pg-tester.names :as names]
            [pg-tester.types :as types]))

(def database "pg_tester")
(def owner "postgres")

(defn- yes-no [b] (if b "YES" "NO"))

(defn format-type
  "the type name postgres's format_type gives"
  [t]
  (cond
    (types/array-elem t) (str (format-type (types/array-elem t)) "[]")
    (types/enum-name t) (names/display (types/enum-name t))
    :else (types/type-name t)))

(defn- data-type
  [t]
  (cond
    (types/array-elem t) "ARRAY"
    (types/enum-name t) "USER-DEFINED"
    :else (types/type-name t)))

(defn- udt-name
  [t]
  (:name (types/type-info t)))

(defn- quote-literal
  [s]
  (str "'" (str/replace s "'" "''") "'"))

(defn- default-text
  "column_default: the default expression as postgres prints it, for the common forms"
  [{:keys [default sequence type identity]}]
  (cond
    identity nil
    sequence (str "nextval(" (quote-literal (names/display sequence)) "::regclass)")
    (nil? default) nil
    :else (let [[op v lit-type] default]
            (case op
              :lit (cond
                     (nil? v) nil
                     (boolean? v) (str v)
                     (and (number? v) (not (neg? v)) (= :numeric (types/category type))) (str v)
                     (number? v) (str (quote-literal (str v)) "::" (format-type type))
                     :else (str (quote-literal (str v)) "::" (format-type (if (= :unknown lit-type) type lit-type))))
              :fn (when (empty? (nth default 2))
                    (if (#{"current_timestamp" "current_date" "localtimestamp" "current_user"} v)
                      (str/upper-case v)
                      (str v "()")))
              nil))))

(defn- precision
  [{:keys [type args]}]
  (case type
    :int2 [16 2 0]
    :int4 [32 2 0]
    :int8 [64 2 0]
    :float4 [24 2 nil]
    :float8 [53 2 nil]
    :numeric (if-let [p (first args)] [(int p) 10 (int (or (second args) 0))] [nil 10 nil])
    [nil nil nil]))

(defn- max-length
  [{:keys [type args]}]
  (case type
    :varchar (some-> (first args) int)
    :bpchar (int (or (first args) 1))
    nil))

(defn- datetime-precision
  [t]
  (case t
    (:timestamp :timestamptz :interval) (int 6)
    :date (int 0)
    nil))

(defn- sorted-tables
  [db]
  (sort-by key (:tables db)))

(defn- key-constraints
  "[table constraint type] for primary keys, uniques and foreign keys, as table_constraints lists them"
  [db]
  (for [[tn t] (sorted-tables db)
        c (concat (map #(assoc % :kind (if (:primary %) "PRIMARY KEY" "UNIQUE")) (remove :index-only (:uniques t)))
                  (map #(assoc % :kind "FOREIGN KEY") (:fks t))
                  (map #(assoc % :kind "CHECK") (:checks t)))]
    [tn c]))

(defn- referenced-unique
  "the unique constraint of the referenced table a foreign key uses"
  [db fk]
  (let [ref (get-in db [:tables (:ref-table fk)])]
    (first (filter #(and (not (:index-only %)) (= (set (:columns %)) (set (:ref-columns fk)))) (:uniques ref)))))

(defn- rule
  [action]
  (case action
    :cascade "CASCADE"
    :set-null "SET NULL"
    :set-default "SET DEFAULT"
    :restrict "RESTRICT"
    "NO ACTION"))

(defn- sequence-type
  [sq]
  (or (:type-name sq) "bigint"))

(defn- last-value
  [sq]
  (let [{:keys [value called]} @(:state sq)]
    (when called (long value))))

(defn- index-def
  [index-name table unique cols]
  (str "CREATE " (when unique "UNIQUE ") "INDEX " index-name " ON " table " USING btree (" (str/join ", " cols) ")"))

(defn- indexes
  "[table index-name definition] for constraint indexes and CREATE INDEX indexes"
  [db]
  (concat
   (for [[tn t] (sorted-tables db) u (:uniques t) :when (not (:index-only u))]
     [tn (:name u) (index-def (:name u) tn true (:columns u))])
   (for [[n idx] (sort-by key (:indexes db))]
     [(:table idx) (names/bare n) (index-def (names/bare n) (:table idx) (:unique idx) (map #(or (:column %) "expr") (:elements idx)))])))

(defn- schema-rows
  "[oid name owner-oid owner] per schema"
  [db]
  (concat [[11 "pg_catalog" 10 owner]
           [99 "pg_toast" 10 owner]
           [13000 "information_schema" 10 owner]]
          (map-indexed (fn [i s]
                         (if (= "public" s)
                           [2200 s 6171 "pg_database_owner"]
                           [(+ 16384 i) s 10 owner]))
                       (sort (:schemas db)))))

(defn- simple-view?
  "postgres can write through views over one table with no grouping, distinct or limits"
  [{:keys [query]}]
  (let [{:keys [from joins group-by having distinct distinct-on limit offset set-op values windows items]} query]
    (and (:table from) (empty? joins) (empty? group-by) (nil? having) (not distinct) (nil? distinct-on)
         (nil? limit) (nil? offset) (nil? set-op) (nil? values) (empty? windows)
         (not-any? #(and (vector? %) (#{:fn :window} (first %))
                         (or (= :window (first %))
                             (#{"count" "sum" "avg" "min" "max" "array_agg" "string_agg" "bool_and" "bool_or" "every" "json_agg" "jsonb_agg" "json_object_agg" "jsonb_object_agg"} (second %))))
                   (tree-seq coll? seq items)))))

(defn- identity-sequence?
  [db sq]
  (let [[tn cn] (:owned-by sq)]
    (some #(and (= cn (:name %)) (:identity %)) (get-in db [:tables tn :columns]))))

(def ^:private relations
  {["information_schema" "tables"]
   {:columns [["table_catalog" :text] ["table_schema" :text] ["table_name" :text] ["table_type" :text]
              ["self_referencing_column_name" :text] ["reference_generation" :text]
              ["user_defined_type_catalog" :text] ["user_defined_type_schema" :text] ["user_defined_type_name" :text]
              ["is_insertable_into" :text] ["is_typed" :text] ["commit_action" :text]]
    :rows (fn [db]
            (concat
             (for [[tn _] (sorted-tables db)]
               [database (names/schema-of tn) (names/bare tn) "BASE TABLE" nil nil nil nil nil "YES" "NO" nil])
             (for [[vn v] (sort-by key (:views db))]
               [database (names/schema-of vn) (names/bare vn) "VIEW" nil nil nil nil nil (yes-no (simple-view? v)) "NO" nil])))}

   ["information_schema" "columns"]
   {:columns [["table_catalog" :text] ["table_schema" :text] ["table_name" :text] ["column_name" :text]
              ["ordinal_position" :int4] ["column_default" :text] ["is_nullable" :text] ["data_type" :text]
              ["character_maximum_length" :int4] ["numeric_precision" :int4] ["numeric_precision_radix" :int4]
              ["numeric_scale" :int4] ["datetime_precision" :int4] ["udt_catalog" :text] ["udt_schema" :text]
              ["udt_name" :text] ["is_identity" :text] ["identity_generation" :text] ["is_generated" :text]
              ["is_updatable" :text]]
    :rows (fn [db]
            (concat
             (for [[tn t] (sorted-tables db)
                   [i c] (map-indexed vector (:columns t))
                   :let [[p radix scale] (precision c)
                         t (:type c)]]
               [database (names/schema-of tn) (names/bare tn) (:name c) (int (inc i)) (default-text c) (yes-no (not (:not-null c))) (data-type t)
                (max-length c) (some-> p int) (some-> radix int) (some-> scale int) (datetime-precision t)
                database (or (names/schema-of (types/enum-name (or (types/array-elem t) t))) "pg_catalog") (udt-name t)
                (yes-no (:identity c)) (case (:identity c) :always "ALWAYS" :by-default "BY DEFAULT" nil)
                "NEVER" "YES"])
             (for [[vn v] (sort-by key (:views db))
                   [i [n t]] (map-indexed vector (map vector (:columns v) (:types v)))
                   :let [[p radix scale] (precision {:type t})]]
               [database (names/schema-of vn) (names/bare vn) n (int (inc i)) nil "YES" (data-type t)
                nil (some-> p int) (some-> radix int) (some-> scale int) (datetime-precision t)
                database (or (names/schema-of (types/enum-name (or (types/array-elem t) t))) "pg_catalog") (udt-name t)
                "NO" nil "NEVER" "NO"])))}

   ["information_schema" "schemata"]
   {:columns [["catalog_name" :text] ["schema_name" :text] ["schema_owner" :text]
              ["default_character_set_catalog" :text] ["default_character_set_schema" :text]
              ["default_character_set_name" :text] ["sql_path" :text]]
    :rows (fn [db]
            (for [[_ s _ role] (schema-rows db)]
              [database s role nil nil nil nil]))}

   ["information_schema" "views"]
   {:columns [["table_catalog" :text] ["table_schema" :text] ["table_name" :text] ["view_definition" :text]
              ["check_option" :text] ["is_updatable" :text] ["is_insertable_into" :text]
              ["is_trigger_updatable" :text] ["is_trigger_deletable" :text] ["is_trigger_insertable_into" :text]]
    :rows (fn [db]
            (for [[vn v] (sort-by key (:views db))
                  :let [simple (yes-no (simple-view? v))]]
              [database (names/schema-of vn) (names/bare vn) nil "NONE" simple simple "NO" "NO" "NO"]))}

   ["information_schema" "sequences"]
   {:columns [["sequence_catalog" :text] ["sequence_schema" :text] ["sequence_name" :text] ["data_type" :text]
              ["numeric_precision" :int4] ["numeric_precision_radix" :int4] ["numeric_scale" :int4]
              ["start_value" :text] ["minimum_value" :text] ["maximum_value" :text] ["increment" :text]
              ["cycle_option" :text]]
    :rows (fn [db]
            (for [[n sq] (sort-by key (:sequences db))
                  :when (not (identity-sequence? db sq))
                  :let [t (sequence-type sq)]]
              [database (names/schema-of n) (names/bare n) t (int ({"smallint" 16 "integer" 32} t 64)) (int 2) (int 0)
               (str (:start sq)) (str (:min sq)) (str (:max sq)) (str (:increment sq)) (yes-no (:cycle sq))]))}

   ["information_schema" "table_constraints"]
   {:columns [["constraint_catalog" :text] ["constraint_schema" :text] ["constraint_name" :text]
              ["table_catalog" :text] ["table_schema" :text] ["table_name" :text] ["constraint_type" :text]
              ["is_deferrable" :text] ["initially_deferred" :text] ["enforced" :text] ["nulls_distinct" :text]]
    :rows (fn [db]
            (for [[tn c] (key-constraints db)]
              [database (names/schema-of tn) (:name c) database (names/schema-of tn) (names/bare tn) (:kind c) "NO" "NO" "YES"
               (when (#{"PRIMARY KEY" "UNIQUE"} (:kind c)) "YES")]))}

   ["information_schema" "key_column_usage"]
   {:columns [["constraint_catalog" :text] ["constraint_schema" :text] ["constraint_name" :text]
              ["table_catalog" :text] ["table_schema" :text] ["table_name" :text] ["column_name" :text]
              ["ordinal_position" :int4] ["position_in_unique_constraint" :int4]]
    :rows (fn [db]
            (for [[tn c] (key-constraints db)
                  :when (not= "CHECK" (:kind c))
                  :let [u (when (= "FOREIGN KEY" (:kind c)) (referenced-unique db c))]
                  [i col] (map-indexed vector (:columns c))]
              [database (names/schema-of tn) (:name c) database (names/schema-of tn) (names/bare tn) col (int (inc i))
               (when u (some-> (.indexOf ^java.util.List (:columns u) (nth (:ref-columns c) i)) inc int))]))}

   ["information_schema" "referential_constraints"]
   {:columns [["constraint_catalog" :text] ["constraint_schema" :text] ["constraint_name" :text]
              ["unique_constraint_catalog" :text] ["unique_constraint_schema" :text] ["unique_constraint_name" :text]
              ["match_option" :text] ["update_rule" :text] ["delete_rule" :text]]
    :rows (fn [db]
            (for [[tn t] (sorted-tables db) fk (:fks t)]
              [database (names/schema-of tn) (:name fk) database (names/schema-of (:ref-table fk)) (:name (referenced-unique db fk))
               "NONE" (rule (:on-update fk)) (rule (:on-delete fk))]))}

   ["pg_catalog" "pg_tables"]
   {:columns [["schemaname" :text] ["tablename" :text] ["tableowner" :text] ["tablespace" :text]
              ["hasindexes" :bool] ["hasrules" :bool] ["hastriggers" :bool] ["rowsecurity" :bool]]
    :rows (fn [db]
            (let [referenced (set (for [[_ t] (:tables db) fk (:fks t)] (:ref-table fk)))]
              (for [[tn t] (sorted-tables db)]
                [(names/schema-of tn) (names/bare tn) owner nil
                 (boolean (or (some (complement :index-only) (:uniques t)) (some #(= tn (:table %)) (vals (:indexes db)))))
                 false (boolean (or (seq (:fks t)) (referenced tn))) false])))}

   ["pg_catalog" "pg_indexes"]
   {:columns [["schemaname" :text] ["tablename" :text] ["indexname" :text] ["tablespace" :text] ["indexdef" :text]]
    :rows (fn [db] (for [[tn n def] (indexes db)] [(names/schema-of tn) (names/bare tn) n nil def]))}

   ["pg_catalog" "pg_views"]
   {:columns [["schemaname" :text] ["viewname" :text] ["viewowner" :text] ["definition" :text]]
    :rows (fn [db] (for [[vn _] (sort-by key (:views db))] [(names/schema-of vn) (names/bare vn) owner nil]))}

   ["pg_catalog" "pg_sequences"]
   {:columns [["schemaname" :text] ["sequencename" :text] ["sequenceowner" :text] ["data_type" :text]
              ["start_value" :int8] ["min_value" :int8] ["max_value" :int8] ["increment_by" :int8]
              ["cycle" :bool] ["cache_size" :int8] ["last_value" :int8]]
    :rows (fn [db]
            (for [[n sq] (sort-by key (:sequences db))]
              [(names/schema-of n) (names/bare n) owner (sequence-type sq) (long (:start sq)) (long (:min sq)) (long (:max sq))
               (long (:increment sq)) (boolean (:cycle sq)) 1 (last-value sq)]))}

   ["pg_catalog" "pg_namespace"]
   {:columns [["oid" :int8] ["nspname" :text] ["nspowner" :int8] ["nspacl" :text]]
    :rows (fn [db]
            (for [[oid s owner-oid _] (schema-rows db)]
              [oid s owner-oid nil]))}})

(defn relation
  "{:columns [[name type]...] :rows (fn [db])} for a catalog relation, nil for other names.
  pg_catalog relations are visible without a schema, as they are on the search path"
  [rel-schema rel-name]
  (case rel-schema
    ("information_schema" "pg_catalog") (get relations [rel-schema rel-name])
    nil (get relations ["pg_catalog" rel-name])
    nil))

(defn catalog-schema?
  [s]
  (contains? #{"information_schema" "pg_catalog"} s))
