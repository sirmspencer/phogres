(ns pg-tester.types
  "postgres type names, value coercion and jdbc type metadata.
  values are stored as the classes pgjdbc returns from getObject."
  (:require [clojure.string :as str]
            [pg-tester.error :as err]
            [pg-tester.interval :as interval]
            [pg-tester.json :as json]
            [pg-tester.names :as names]
            [pg-tester.textsearch :as ts])
  (:import [java.math BigDecimal RoundingMode]
           [java.sql Timestamp Types]
           [java.time Instant LocalDate LocalDateTime OffsetDateTime ZonedDateTime ZoneId ZoneOffset]
           [java.time.format DateTimeParseException]
           [java.time.temporal ChronoUnit]
           [java.util UUID]))

(def type-names
  {"smallint" :int2 "int2" :int2 "smallserial" :int2 "serial2" :int2
   "int" :int4 "integer" :int4 "int4" :int4 "serial" :int4 "serial4" :int4
   "bigint" :int8 "int8" :int8 "bigserial" :int8 "serial8" :int8
   "numeric" :numeric "decimal" :numeric
   "real" :float4 "float4" :float4
   "double precision" :float8 "float8" :float8 "float" :float8
   "text" :text
   ;; regclass values are relation names; sequence functions resolve them by name
   "regclass" :text
   "varchar" :varchar "character varying" :varchar
   "char" :bpchar "character" :bpchar "bpchar" :bpchar
   "boolean" :bool "bool" :bool
   "uuid" :uuid
   "timestamp" :timestamp "timestamp without time zone" :timestamp
   "timestamptz" :timestamptz "timestamp with time zone" :timestamptz
   "date" :date
   "json" :json "jsonb" :jsonb
   "tsvector" :tsvector "tsquery" :tsquery
   "bytea" :bytea
   "interval" :interval})

(def serial-names #{"smallserial" "serial2" "serial" "serial4" "bigserial" "serial8"})

(def ^:private info
  {:int2 ["int2" Types/SMALLINT "java.lang.Integer" "smallint" :numeric]
   :int4 ["int4" Types/INTEGER "java.lang.Integer" "integer" :numeric]
   :int8 ["int8" Types/BIGINT "java.lang.Long" "bigint" :numeric]
   :numeric ["numeric" Types/NUMERIC "java.math.BigDecimal" "numeric" :numeric]
   :float4 ["float4" Types/REAL "java.lang.Float" "real" :numeric]
   :float8 ["float8" Types/DOUBLE "java.lang.Double" "double precision" :numeric]
   :text ["text" Types/VARCHAR "java.lang.String" "text" :string]
   :varchar ["varchar" Types/VARCHAR "java.lang.String" "character varying" :string]
   :bpchar ["bpchar" Types/CHAR "java.lang.String" "character" :string]
   :bool ["bool" Types/BIT "java.lang.Boolean" "boolean" :bool]
   :uuid ["uuid" Types/OTHER "java.util.UUID" "uuid" :uuid]
   :timestamp ["timestamp" Types/TIMESTAMP "java.sql.Timestamp" "timestamp without time zone" :datetime]
   :timestamptz ["timestamptz" Types/TIMESTAMP "java.sql.Timestamp" "timestamp with time zone" :datetime]
   :date ["date" Types/DATE "java.sql.Date" "date" :datetime]
   :json ["json" Types/OTHER "org.postgresql.util.PGobject" "json" :json]
   :jsonb ["jsonb" Types/OTHER "org.postgresql.util.PGobject" "jsonb" :json]
   :interval ["interval" Types/OTHER "org.postgresql.util.PGInterval" "interval" :interval]
   :tsvector ["tsvector" Types/OTHER "org.postgresql.util.PGobject" "tsvector" :tsvector]
   :tsquery ["tsquery" Types/OTHER "org.postgresql.util.PGobject" "tsquery" :tsquery]
   :bytea ["bytea" Types/BINARY "[B" "bytea" :bytea]})

(deftype Bytes [^bytes data]
  Object
  (equals [_ o] (and (instance? Bytes o) (java.util.Arrays/equals data ^bytes (.-data ^Bytes o))))
  (hashCode [_] (java.util.Arrays/hashCode data))
  ;; postgres's default hex output
  (toString [_] (str "\\x" (.formatHex (java.util.HexFormat/of) data)))
  Comparable
  (compareTo [_ o] (java.util.Arrays/compareUnsigned data ^bytes (.-data ^Bytes o))))

(defn bytes-value
  "a stored bytea value holding a copy of the array"
  [^bytes b]
  (Bytes. (aclone b)))

(defn bytes-of
  "a copy of a stored bytea value's bytes"
  ^bytes [^Bytes v]
  (aclone ^bytes (.-data v)))

(def ^:dynamic *enums*
  "enum types of the db being executed against, name -> {:labels [...] :positions {label i}}"
  {})

(defn enum-name
  "the type name of an enum type keyword such as :enum/mood"
  [t]
  (when (and (keyword? t) (= "enum" (namespace t)) (not (str/ends-with? (name t) "[]")))
    (name t)))

(defn array-elem
  "element type of an array type such as :int4[], nil for other types"
  [t]
  (when t
    (let [n (name t)]
      (when (str/ends-with? n "[]")
        (keyword (namespace t) (subs n 0 (- (count n) 2)))))))

(defn array-of
  [t]
  (keyword (namespace t) (str (name t) "[]")))

(defn type-info
  [t]
  (if-let [elem (array-elem t)]
    {:name (str "_" (first (info elem (info :text)))) :sql-type Types/ARRAY :class-name "java.sql.Array"}
    (if-let [n (enum-name t)]
      {:name (names/bare n) :sql-type Types/VARCHAR :class-name "java.lang.String"}
      (let [[n sql-type class-name] (info t (info :text))]
        {:name n :sql-type sql-type :class-name class-name}))))

(defn type-name
  "name used by postgres in error messages"
  [t]
  (if-let [elem (array-elem t)]
    (str (type-name elem) "[]")
    (or (get-in info [t 3]) (if (enum-name t) (names/display (name t)) (name t)))))

(def ^:private categories
  (update-vals info #(nth % 4)))

(defn category
  "type category; each enum type is its own category"
  [t]
  (or (categories t) (when (array-elem t) :array) (when (enum-name t) t)))

(defn value-type
  "postgres type pgjdbc would send for a parameter value"
  [v]
  (cond
    (nil? v) :unknown
    (instance? Integer v) :int4
    (or (instance? Short v) (instance? Byte v)) :int2
    (instance? Long v) :int8
    (or (instance? BigDecimal v) (instance? BigInteger v) (instance? clojure.lang.BigInt v)) :numeric
    (instance? Double v) :float8
    (instance? Float v) :float4
    (string? v) :varchar
    (boolean? v) :bool
    (uuid? v) :uuid
    (or (instance? Timestamp v) (instance? LocalDateTime v)) :timestamp
    (or (instance? OffsetDateTime v) (instance? ZonedDateTime v) (instance? Instant v)) :timestamptz
    (or (instance? java.sql.Date v) (instance? LocalDate v)) :date
    (json/json? v) (:kind v)
    (interval/interval? v) :interval
    (ts/tsvector? v) :tsvector
    (ts/tsquery? v) :tsquery
    (instance? Bytes v) :bytea
    ;; arrays arrive as vectors; an array of only nulls is sent as text[]
    (vector? v) (array-of (or (some #(when (some? %) (value-type %)) (flatten v)) :text))
    :else (err/throw! "07006"
                      "Can't infer the SQL type to use for an instance of %s. Use setObject() with an explicit Types value to specify the type to use."
                      (.getName (class v)))))

(defn assignable?
  "whether a value of type src may be stored in a column of type target without an explicit cast"
  [src target]
  (or (= src :unknown)
      (= :string (category target))
      (= (category src) (category target))))

(defn- invalid
  [t v]
  ;; date and time input errors have their own sqlstate
  (err/throw! (if (#{:timestamp :timestamptz :date} t) "22007" "22P02")
              "invalid input syntax for type %s: \"%s\"" (type-name t) v))

(defn- mismatch
  [t v]
  (err/throw! "42846" "cannot cast type %s to %s" (type-name (value-type v)) (type-name t)))

(defn- ->integer
  [t v]
  (let [n (cond
            (string? v) (try (bigint (BigInteger. (str/trim v)))
                             (catch NumberFormatException _ (invalid t v)))
            (instance? BigDecimal v) (bigint (.setScale ^BigDecimal v 0 RoundingMode/HALF_UP))
            (or (double? v) (float? v)) (bigint (.setScale (BigDecimal/valueOf (double v)) 0 RoundingMode/HALF_EVEN))
            (integer? v) (bigint v)
            (boolean? v) (if v 1 0)
            :else (mismatch t v))
        [lo hi] (case t
                  :int2 [Short/MIN_VALUE Short/MAX_VALUE]
                  :int4 [Integer/MIN_VALUE Integer/MAX_VALUE]
                  :int8 [Long/MIN_VALUE Long/MAX_VALUE])]
    (when-not (<= lo n hi)
      (err/throw! "22003" "%s out of range" (type-name t)))
    (if (= t :int8) (long n) (int n))))

(defn- ->numeric
  [v args]
  (let [^BigDecimal d (cond
                        (instance? BigDecimal v) v
                        (string? v) (try (BigDecimal. (str/trim ^String v))
                                         (catch NumberFormatException _ (invalid :numeric v)))
                        (or (double? v) (float? v)) (BigDecimal/valueOf (double v))
                        (integer? v) (BigDecimal. (str v))
                        :else (mismatch :numeric v))
        d (if (neg? (.scale d)) (.setScale d 0) d)]
    (if-let [[precision scale] args]
      (let [scale (or scale 0)
            d (.setScale d (int scale) RoundingMode/HALF_UP)]
        (when (> (- (.precision d) (.scale d)) (- precision scale))
          (err/throw! "22003" "numeric field overflow"))
        d)
      d)))

(defn- ->float
  [t v]
  (let [d (cond
            (number? v) (double v)
            (string? v) (try (Double/parseDouble (str/trim v))
                             (catch NumberFormatException _ (invalid t v)))
            :else (mismatch t v))]
    (if (= t :float4) (float d) d)))

(declare text-form)

(defn- ->string
  [t v args]
  (let [^String s (text-form v)
        limit (first args)
        length (.codePointCount s 0 (count s))]
    (cond
      (or (= t :text) (and (= t :varchar) (nil? limit))) s
      :else (let [limit (or limit 1)
                  s (if (> length limit)
                      (if (str/blank? (subs s (.offsetByCodePoints s 0 limit)))
                        (subs s 0 (.offsetByCodePoints s 0 limit))
                        (err/throw! "22001" "value too long for type %s(%d)" (type-name t) limit))
                      s)]
              (if (= t :bpchar)
                (str s (str/join (repeat (- limit (.codePointCount ^String s 0 (count s))) \space)))
                s)))))

(defn- ->bool
  [v]
  (cond
    (boolean? v) v
    (integer? v) (not (zero? (long v)))
    (string? v) (case (str/lower-case (str/trim v))
                  ("t" "true" "y" "yes" "on" "1") true
                  ("f" "false" "n" "no" "off" "0") false
                  (invalid :bool v))
    :else (mismatch :bool v)))

(defn- ->uuid
  [v]
  (cond
    (uuid? v) v
    (string? v) (let [hex (str/replace (str/trim v) #"[{}-]" "")]
                  (if (re-matches #"[0-9a-fA-F]{32}" hex)
                    (UUID. (Long/parseUnsignedLong (subs hex 0 16) 16)
                           (Long/parseUnsignedLong (subs hex 16) 16))
                    (invalid :uuid v)))
    :else (mismatch :uuid v)))

(defn- round-micros
  ^Timestamp [^Timestamp ts]
  (if (zero? (mod (.getNanos ts) 1000))
    ts
    (Timestamp/from (.truncatedTo (.plusNanos (.toInstant ts) 500) ChronoUnit/MICROS))))

(def ^:private zone-abbreviations
  {"utc" 0 "ut" 0 "gmt" 0 "z" 0 "est" -5 "edt" -4 "cst" -6 "cdt" -5 "mst" -7 "mdt" -6 "pst" -8 "pdt" -7})

(def ^:private months
  {"jan" 1 "feb" 2 "mar" 3 "apr" 4 "may" 5 "jun" 6 "jul" 7 "aug" 8 "sep" 9 "oct" 10 "nov" 11 "dec" 12})

(defn- parse-written-datetime
  "text in the form java.util.Date.toString and postgres's Postgres DateStyle print:
  [Dow] Mon DD HH:MM[:SS[.fff]] [zone] YYYY [zone]"
  [^String s]
  (when-let [[_ mon day h m sec frac zone1 year zone2]
             (re-matches #"(?i)(?:[a-z]{3}[a-z]*,?\s+)?([a-z]{3})[a-z]*\.?\s+(\d{1,2}),?\s+(\d{1,2}):(\d{2})(?::(\d{2})(?:\.(\d{1,9}))?)?\s+(?:([a-z]+)\s+)?(\d{4})(?:\s+([a-z]+))?"
                         (str/trim s))]
    (let [month (months (str/lower-case mon))
          zone (or zone1 zone2)
          offset (when zone (zone-abbreviations (str/lower-case zone)))
          nanos (if frac (Long/parseLong (subs (str frac "00000000") 0 9)) 0)]
      (when (and month (or (nil? zone) offset) (not (and zone1 zone2)))
        (try
          (let [local (LocalDateTime/of (parse-long year) (int month) (parse-long day) (parse-long h) (parse-long m)
                                        (if sec (parse-long sec) 0) (int nanos))]
            (if offset
              (OffsetDateTime/of local (ZoneOffset/ofHours offset))
              local))
          (catch java.time.DateTimeException _ nil))))))

(defn- parse-datetime
  "parses postgres style timestamp text into a LocalDateTime, OffsetDateTime or LocalDate"
  [t ^String s]
  (let [s (-> (str/trim s)
              (str/replace-first #"^(\d{4}-\d{2}-\d{2}) " "$1T")
              (str/replace #"(T[\d:.]+[+-]\d{2})$" "$1:00"))]
    (or (parse-written-datetime s)
        (try (OffsetDateTime/parse s) (catch DateTimeParseException _ nil))
        (try (LocalDateTime/parse s) (catch DateTimeParseException _ nil))
        (try (LocalDate/parse s) (catch DateTimeParseException _ nil))
        (invalid t s))))

(defn- ->timestamp
  [t v]
  (let [v (if (string? v) (parse-datetime t v) v)]
    (round-micros
     (cond
       (instance? Timestamp v) v
       (instance? Instant v) (Timestamp/from ^Instant v)
       (instance? OffsetDateTime v) (if (= t :timestamp)
                                      (Timestamp/valueOf (.toLocalDateTime ^OffsetDateTime v))
                                      (Timestamp/from (.toInstant ^OffsetDateTime v)))
       (instance? ZonedDateTime v) (Timestamp/from (.toInstant ^ZonedDateTime v))
       (instance? LocalDateTime v) (Timestamp/valueOf ^LocalDateTime v)
       (instance? java.sql.Date v) (Timestamp/valueOf (.atStartOfDay (.toLocalDate ^java.sql.Date v)))
       (instance? LocalDate v) (Timestamp/valueOf (.atStartOfDay ^LocalDate v))
       :else (mismatch t v)))))

(defn- ->date
  [v]
  ;; date input ignores a written time zone
  (let [v (if (string? v)
            (let [p (parse-datetime :date v)]
              (if (instance? OffsetDateTime p) (.toLocalDate ^OffsetDateTime p) p))
            v)]
    (cond
      (instance? java.sql.Date v) v
      (instance? LocalDate v) (java.sql.Date/valueOf ^LocalDate v)
      (instance? Timestamp v) (java.sql.Date/valueOf (.toLocalDate (.toLocalDateTime ^Timestamp v)))
      (instance? LocalDateTime v) (java.sql.Date/valueOf (.toLocalDate ^LocalDateTime v))
      (instance? OffsetDateTime v) (java.sql.Date/valueOf (.toLocalDate (.atZoneSameInstant ^OffsetDateTime v (ZoneId/systemDefault))))
      (instance? ZonedDateTime v) (java.sql.Date/valueOf (.toLocalDate (.withZoneSameInstant ^ZonedDateTime v (ZoneId/systemDefault))))
      (instance? Instant v) (java.sql.Date/valueOf (LocalDate/ofInstant v (ZoneId/systemDefault)))
      :else (mismatch :date v))))

(defn- element-text
  [v]
  (cond
    (boolean? v) (if v "t" "f")
    (instance? Timestamp v) (let [s (str v)] (if (str/ends-with? s ".0") (subs s 0 (- (count s) 2)) s))
    :else (text-form v)))

(defn- quote-element
  [^String s]
  (if (or (empty? s) (re-find #"[,{}\"\\\s]" s) (= "null" (str/lower-case s)))
    (str "\"" (str/replace s #"[\"\\]" #(str "\\" %)) "\"")
    s))

(defn- timestamp-text
  [^LocalDateTime l]
  (let [micros (quot (.getNano l) 1000)]
    (str (.format l (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd HH:mm:ss"))
         (when (pos? micros) (str "." (str/replace (format "%06d" micros) #"0+$" ""))))))

(defn timestamptz-text
  "timestamptz text output in the session time zone, e.g. 2024-01-02 03:04:05+00"
  [^Timestamp ts]
  (let [z (.atZone (.toInstant ts) (ZoneId/systemDefault))
        off (.getTotalSeconds (.getOffset z))
        a (Math/abs off)]
    (str (timestamp-text (.toLocalDateTime z))
         (if (neg? off) "-" "+")
         (format "%02d" (quot a 3600))
         (when-not (zero? (rem a 3600)) (format ":%02d" (quot (rem a 3600) 60))))))

(defn text-form
  "postgres text output of a stored value"
  ^String [v]
  (cond
    (instance? Timestamp v) (timestamp-text (.toLocalDateTime ^Timestamp v))
    (vector? v) (str "{" (str/join "," (map #(cond
                                               (nil? %) "NULL"
                                               (vector? %) (text-form %)
                                               :else (quote-element (element-text %)))
                                            v))
                     "}")
    (json/json? v) (json/text v)
    (interval/interval? v) (interval/text v)
    :else (str v)))

(defn- parse-array
  "postgres array literal text, e.g. {1,2,NULL,\"a b\"}, into nested vectors of strings"
  [t ^String s]
  (let [n (count s)
        fail #(err/throw! "22P02" "malformed array literal: \"%s\"" s)
        pos (int-array [0])
        peek-char #(when (< (aget pos 0) n) (.charAt s (aget pos 0)))
        advance #(aset pos 0 (inc (aget pos 0)))
        skip-ws #(while (let [c (peek-char)] (and c (Character/isWhitespace (char c)))) (advance))]
    (letfn [(element []
              (skip-ws)
              (case (peek-char)
                \{ (array)
                \" (do (advance)
                       (let [sb (StringBuilder.)]
                         (loop []
                           (let [c (or (peek-char) (fail))]
                             (advance)
                             (cond
                               (= c \") (str sb)
                               (= c \\) (do (.append sb (or (peek-char) (fail))) (advance) (recur))
                               :else (do (.append sb c) (recur)))))))
                (let [start (aget pos 0)]
                  (while (and (peek-char) (not (#{\, \}} (peek-char)))) (advance))
                  (let [raw (str/trim (subs s start (aget pos 0)))]
                    (cond
                      (empty? raw) (fail)
                      (= "null" (str/lower-case raw)) ::null
                      :else raw)))))
            (array []
              (skip-ws)
              (when-not (= \{ (peek-char)) (fail))
              (advance)
              (skip-ws)
              (if (= \} (peek-char))
                (do (advance) [])
                (loop [acc []]
                  (let [acc (conj acc (element))]
                    (skip-ws)
                    (case (peek-char)
                      \, (do (advance) (recur acc))
                      \} (do (advance) acc)
                      (fail))))))]
      (let [v (array)]
        (skip-ws)
        (when (< (aget pos 0) n) (fail))
        v))))

(declare coerce)

(defn- ->array
  [t v args]
  (let [elem (array-elem t)
        convert (fn convert [x]
                  (cond
                    (= ::null x) nil
                    (vector? x) (mapv convert x)
                    :else (coerce x elem args)))]
    (cond
      (vector? v) (mapv convert v)
      (string? v) (mapv convert (parse-array t v))
      :else (mismatch t v))))

(defn- ->json
  [t v]
  (cond
    (json/json? v) (json/convert v t)
    (string? v) (json/parse t v)
    :else (mismatch t v)))

(defn- ->interval
  [v]
  (cond
    (interval/interval? v) v
    (string? v) (interval/parse v)
    :else (mismatch :interval v)))

(defn coerce
  "converts v to the stored representation of type t. args are type modifiers, e.g. [10 2]"
  [v t args]
  (when (some? v)
    (case t
      (:json :jsonb) (->json t v)
      :interval (->interval v)
      :tsvector (cond (ts/tsvector? v) v (string? v) (ts/parse-tsvector v) :else (mismatch t v))
      :tsquery (cond (ts/tsquery? v) v (string? v) (ts/parse-tsquery v false) :else (mismatch t v))
      (:int2 :int4 :int8) (->integer t v)
      :numeric (->numeric v args)
      (:float4 :float8) (->float t v)
      (:text :varchar :bpchar) (->string t v args)
      :bool (->bool v)
      :uuid (->uuid v)
      (:timestamp :timestamptz) (->timestamp t v)
      :date (->date v)
      :bytea (if (instance? Bytes v) v (mismatch t v))
      :unknown v
      (cond
        (array-elem t) (->array t v args)
        (enum-name t) (let [n (enum-name t)
                            {:keys [positions]} (or (get *enums* n) (err/throw! "42704" "type \"%s\" does not exist" n))]
                        (when-not (string? v) (mismatch t v))
                        (if (contains? positions v)
                          v
                          (err/throw! "22P02" "invalid input value for enum %s: \"%s\"" (names/display n) v)))
        :else (err/throw! "42704" "type \"%s\" does not exist" (name t))))))

(defn stored-param
  "a java.time parameter in the form stored values take; its type comes from the
  original value, so an OffsetDateTime stays timestamptz"
  [v]
  (if (or (instance? LocalDateTime v) (instance? OffsetDateTime v) (instance? LocalDate v))
    (coerce v (value-type v) nil)
    v))

(defn regclass-name
  "the relation a regclass text names, schema.name when it has a schema. unquoted
  names fold to lower case"
  [s]
  (when (some? s)
    (let [ident (fn [part]
                  (if (and (> (count part) 1) (str/starts-with? part "\"") (str/ends-with? part "\""))
                    (str/replace (subs part 1 (dec (count part))) "\"\"" "\"")
                    (str/lower-case part)))
          parts (map ident (str/split (str/trim (str s)) #"\.(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)"))]
      (str/join "." (take-last 2 parts)))))
