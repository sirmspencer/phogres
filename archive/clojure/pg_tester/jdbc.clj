(ns pg-tester.jdbc
  "java.sql implementations backed by the in-memory engine"
  (:require [clojure.string :as str]
            [pg-tester.engine :as engine]
            [pg-tester.error :as err]
            [pg-tester.interval :as interval]
            [pg-tester.json :as json]
            [pg-tester.names :as names]
            [pg-tester.params :as params]
            [pg-tester.parse :as parse]
            [pg-tester.types :as types])
  (:import [java.math BigDecimal]
           [java.sql BatchUpdateException Connection ParameterMetaData PreparedStatement ResultSet ResultSetMetaData SQLException SQLFeatureNotSupportedException Statement Timestamp]
           [java.time Instant LocalDate LocalDateTime OffsetDateTime ZoneOffset]
           [java.time.temporal ChronoUnit]
           [javax.sql DataSource]))

(defn- now-ts
  []
  (Timestamp/from (.truncatedTo (Instant/now) ChronoUnit/MICROS)))

(defn- unwrap
  [obj ^Class iface]
  (if (instance? iface obj)
    obj
    (throw (SQLException. (str "Cannot unwrap to " (.getName iface))))))

;; values pgjdbc represents with its own classes. pg-tester doesn't depend on pgjdbc,
;; so its classes are used through reflection when the application has them

(def ^:private pg-object-class
  (try (Class/forName "org.postgresql.util.PGobject") (catch ClassNotFoundException _ nil)))

(def ^:private pg-interval-class
  (try (Class/forName "org.postgresql.util.PGInterval") (catch ClassNotFoundException _ nil)))

(defn- call
  [obj method & args]
  (clojure.lang.Reflector/invokeInstanceMethod obj method (object-array args)))

(defn- pg-object
  [kind ^String text]
  (if pg-object-class
    (doto (.newInstance (.getConstructor ^Class pg-object-class (make-array Class 0)) (object-array 0))
      (call "setType" (name kind))
      (call "setValue" text))
    text))

(defn- pg-interval
  [v]
  (if pg-interval-class
    (let [months (long (:months v))
          micros (long (:micros v))
          hour (* 3600 1000000)]
      (clojure.lang.Reflector/invokeConstructor
       pg-interval-class
       (object-array [(int (quot months 12)) (int (rem months 12)) (int (:days v))
                      (int (quot micros hour)) (int (quot (rem micros hour) 60000000))
                      (double (/ (rem micros 60000000) 1e6))])))
    (interval/text v)))

(def ^:private as-pgjdbc-array
  "wraps arrays as pgjdbc PgArray instances when pgjdbc is on the classpath, as code
  written against pgjdbc expects"
  (when (try (Class/forName "org.postgresql.jdbc.PgArray") (catch ClassNotFoundException _ nil))
    (requiring-resolve 'pg-tester.pgjdbc-array/wrap)))

(defn- sql-array
  "a java.sql.Array holding a vector of stored values"
  ^java.sql.Array [elem-type values]
  (let [info (types/type-info elem-type)
        element-class (try (Class/forName (:class-name info)) (catch ClassNotFoundException _ Object))
        java-array (fn java-array [vs]
                     ;; multi-dimensional arrays nest Object arrays
                     (let [nested (some vector? vs)
                           a (make-array (if nested Object element-class) (count vs))]
                       (dotimes [i (count vs)]
                         (let [v (nth vs i)]
                           (aset ^objects a i (cond (vector? v) (java-array v)
                                                    (instance? pg_tester.types.Bytes v) (types/bytes-of v)
                                                    :else v))))
                       a))]
    (cond-> (reify java.sql.Array
              (getBaseTypeName [_] (:name info))
              (getBaseType [_] (int (:sql-type info)))
              (^Object getArray [_] (java-array values))
              (^Object getArray [_ ^java.util.Map _] (java-array values))
              (^Object getArray [_ ^long index ^int n] (java-array (subvec values (dec index) (min (count values) (+ (dec index) n)))))
              (^Object getArray [this ^long index ^int n ^java.util.Map _] (.getArray this index n))
              (^ResultSet getResultSet [_] (throw (SQLFeatureNotSupportedException. "pg-tester does not support getResultSet")))
              (^ResultSet getResultSet [_ ^java.util.Map _] (throw (SQLFeatureNotSupportedException. "pg-tester does not support getResultSet")))
              (^ResultSet getResultSet [_ ^long _ ^int _] (throw (SQLFeatureNotSupportedException. "pg-tester does not support getResultSet")))
              (^ResultSet getResultSet [_ ^long _ ^int _ ^java.util.Map _] (throw (SQLFeatureNotSupportedException. "pg-tester does not support getResultSet")))
              (free [_])
              (toString [_] (types/text-form values)))
      as-pgjdbc-array as-pgjdbc-array)))

(defn- jdbc-object
  "the object getObject returns for a stored value of type t"
  [t v]
  (when (some? v)
    (if-let [elem (types/array-elem t)]
      (sql-array elem v)
      (case t
        (:json :jsonb) (pg-object t (json/text v))
        (:tsvector :tsquery) (pg-object t (str v))
        :interval (pg-interval v)
        :bytea (types/bytes-of v)
        v))))

(defn- param-value
  "converts what an application binds into a stored value"
  [v]
  (cond
    (nil? v) nil
    (bytes? v) (types/bytes-value v)
    ;; pgjdbc can't send these without an explicit type
    (or (instance? Instant v) (instance? java.time.ZonedDateTime v))
    (throw (SQLException. (str "Can't infer the SQL type to use for an instance of " (.getName (class v))
                               ". Use setObject() with an explicit Types value to specify the type to use.")
                          "07006"))
    (and pg-object-class (instance? ^Class pg-object-class v))
    (let [kind (call v "getType")
          text (call v "getValue")]
      (cond
        (and pg-interval-class (instance? ^Class pg-interval-class v))
        (interval/parse (str (call v "getYears") " years " (call v "getMonths") " mons " (call v "getDays") " days "
                             (call v "getHours") " hours " (call v "getMinutes") " minutes " (call v "getSeconds") " seconds"))
        (nil? text) nil
        (#{"json" "jsonb"} kind) (json/parse (keyword kind) text)
        (#{"tsvector" "tsquery"} kind) (types/coerce text (keyword kind) nil)
        :else text))
    (instance? java.sql.Array v) (let [^java.sql.Array a v
                                       elem (get types/type-names (str/lower-case (.getBaseTypeName a)) :text)]
                                   (types/coerce (mapv param-value (seq ^objects (.getArray a))) (types/array-of elem) nil))
    (.isArray (class v)) (mapv param-value (seq v))
    :else v))

;; parameter metadata

(defn- parameter-meta
  "describes parameters by the types postgres would infer for them"
  ^ParameterMetaData [db conn-state stmt]
  (let [state @conn-state
        types (if stmt
                (binding [names/*search-path* (names/session-path (:session state))]
                  (params/param-types (or (:tx state) @(:state db)) stmt))
                [])
        info (fn [i]
               (when-not (<= 1 i (count types))
                 (err/throw! "22023" "The parameter index is out of range: %d, number of parameters: %d." i (count types)))
               (types/type-info (nth types (dec i))))]
    (reify ParameterMetaData
      (getParameterCount [_] (count types))
      (getParameterType [_ i] (:sql-type (info i)))
      (getParameterTypeName [_ i] (:name (info i)))
      (getParameterClassName [_ i] (:class-name (info i)))
      (getParameterMode [_ _] ParameterMetaData/parameterModeIn)
      (isNullable [_ _] ParameterMetaData/parameterNullableUnknown)
      (isSigned [_ i] (= :numeric (types/category (nth types (dec i)))))
      (getPrecision [_ _] 0)
      (getScale [_ _] 0)
      (unwrap [this iface] (if (.isInstance ^Class iface this) this (throw (SQLException. (str "Cannot unwrap to " (.getName ^Class iface))))))
      (isWrapperFor [this iface] (.isInstance ^Class iface this)))))

;; result sets

(defn- result-meta
  ^ResultSetMetaData [columns]
  (let [col (fn [i] (nth columns (dec i)))
        info (fn [i] (types/type-info (:type (col i))))]
    (reify ResultSetMetaData
      (getColumnCount [_] (count columns))
      (getColumnLabel [_ i] (:label (col i)))
      (getColumnName [_ i] (:label (col i)))
      (getTableName [_ i] (or (:table (col i)) ""))
      (getSchemaName [_ _] "")
      (getCatalogName [_ _] "")
      (getColumnType [_ i] (:sql-type (info i)))
      (getColumnTypeName [_ i] (:name (info i)))
      (getColumnClassName [_ i] (:class-name (info i)))
      (isNullable [_ _] ResultSetMetaData/columnNullableUnknown)
      (isAutoIncrement [_ _] false)
      (isCaseSensitive [_ _] true)
      (isSearchable [_ _] true)
      (isCurrency [_ _] false)
      (isSigned [_ i] (= :numeric (types/category (:type (col i)))))
      (isReadOnly [_ _] false)
      (isWritable [_ _] true)
      (isDefinitelyWritable [_ _] false)
      (getPrecision [_ _] 0)
      (getScale [_ _] 0)
      (getColumnDisplaySize [_ _] Integer/MAX_VALUE)
      (unwrap [this iface] (unwrap this iface))
      (isWrapperFor [this iface] (instance? iface this)))))

(defn- convert-to
  [v ^Class cls]
  (cond
    (nil? v) nil
    (instance? cls v) v
    (= cls LocalDateTime) (.toLocalDateTime ^Timestamp v)
    (= cls OffsetDateTime) (.atOffset (.toInstant ^Timestamp v) ZoneOffset/UTC)
    (= cls Instant) (.toInstant ^Timestamp v)
    (= cls LocalDate) (.toLocalDate ^java.sql.Date v)
    (= cls String) (str v)
    :else (throw (SQLException. (str "conversion to " (.getName cls) " from " (.getName (class v)) " not supported") "22023"))))

(defn- result-set
  ^ResultSet [stmt {:keys [columns rows]}]
  (let [pos (atom -1)
        closed (atom false)
        was-null (atom false)
        n (count rows)
        meta (result-meta columns)
        label->idx (reduce (fn [m [i c]] (update m (str/lower-case (:label c)) #(or % (inc i))))
                           {}
                           (map-indexed vector columns))
        value (fn [i]
                (when-not (< -1 @pos n)
                  (err/throw! "24000" "ResultSet not positioned properly, perhaps you need to call next."))
                (when-not (<= 1 i (count columns))
                  (err/throw! "22023" "The column index is out of range: %d, number of columns: %d." i (count columns)))
                (let [v (nth (nth rows @pos) (dec i))]
                  (reset! was-null (nil? v))
                  v))
        find-col (fn [^String label]
                   (or (label->idx (str/lower-case label))
                       (err/throw! "42703" "The column name %s was not found in this ResultSet." label)))
        or-zero (fn [v f] (if (nil? v) (f 0) (f v)))
        ;; arrays, json and intervals convert to the objects pgjdbc returns
        converters (mapv (fn [{t :type}]
                           (when (or (#{:json :jsonb :interval :tsvector :tsquery :bytea} t) (types/array-elem t))
                             #(jdbc-object t %)))
                         columns)
        object (fn [i]
                 (let [v (value i)]
                   (if-let [convert (nth converters (dec i))]
                     (convert v)
                     v)))
        text (fn [i] (some-> (value i) types/text-form))
        ;; other types give their text's bytes, as pgjdbc does
        bytes-at (fn [i] (let [v (value i)]
                           (cond (nil? v) nil
                                 (instance? pg_tester.types.Bytes v) (types/bytes-of v)
                                 :else (.getBytes (types/text-form v) "UTF-8"))))]
    (reify ResultSet
      (next [_] (if (< @pos n) (< (swap! pos inc) n) false))
      (close [_] (reset! closed true))
      (isClosed [_] @closed)
      (wasNull [_] @was-null)
      (getMetaData [_] meta)
      (getStatement [_] stmt)
      (findColumn [_ label] (find-col label))
      (getRow [_] (if (< -1 @pos n) (inc @pos) 0))
      (isBeforeFirst [_] (and (pos? n) (= -1 @pos)))
      (isAfterLast [_] (and (pos? n) (>= @pos n)))
      (getType [_] ResultSet/TYPE_FORWARD_ONLY)
      (getConcurrency [_] ResultSet/CONCUR_READ_ONLY)
      (getHoldability [_] ResultSet/HOLD_CURSORS_OVER_COMMIT)
      (getFetchSize [_] 0)
      (setFetchSize [_ _])
      (getWarnings [_] nil)
      (clearWarnings [_])
      (^Object getObject [_ ^int i] (object i))
      (^Object getObject [_ ^String l] (object (find-col l)))
      (^Object getObject [_ ^int i ^Class cls] (convert-to (object i) cls))
      (^Object getObject [_ ^String l ^Class cls] (convert-to (object (find-col l)) cls))
      (^String getString [_ ^int i] (text i))
      (^String getString [_ ^String l] (text (find-col l)))
      (^bytes getBytes [_ ^int i] (bytes-at i))
      (^bytes getBytes [_ ^String l] (bytes-at (find-col l)))
      (^java.sql.Array getArray [_ ^int i] (object i))
      (^java.sql.Array getArray [_ ^String l] (object (find-col l)))
      (^int getInt [_ ^int i] (or-zero (value i) int))
      (^int getInt [_ ^String l] (or-zero (value (find-col l)) int))
      (^long getLong [_ ^int i] (or-zero (value i) long))
      (^long getLong [_ ^String l] (or-zero (value (find-col l)) long))
      (^double getDouble [_ ^int i] (or-zero (value i) double))
      (^double getDouble [_ ^String l] (or-zero (value (find-col l)) double))
      (^boolean getBoolean [_ ^int i] (boolean (value i)))
      (^boolean getBoolean [_ ^String l] (boolean (value (find-col l))))
      (^BigDecimal getBigDecimal [_ ^int i] (some-> (value i) bigdec))
      (^BigDecimal getBigDecimal [_ ^String l] (some-> (value (find-col l)) bigdec))
      (^Timestamp getTimestamp [_ ^int i] (value i))
      (^Timestamp getTimestamp [_ ^String l] (value (find-col l)))
      (^java.sql.Date getDate [_ ^int i] (value i))
      (^java.sql.Date getDate [_ ^String l] (value (find-col l)))
      (unwrap [this iface] (unwrap this iface))
      (isWrapperFor [this iface] (instance? iface this)))))

;; execution

(defn- ensure-tx!
  "starts the connection's working copy on first use. :base is the committed db it started from"
  [db conn-state]
  (swap! conn-state (fn [s]
                      (if (nil? (:tx s))
                        (let [committed @(:state db)]
                          (assoc s :tx committed :base committed :tx-now (now-ts)))
                        s))))

(defn- rebase!
  "read committed: a transaction's next statement sees what others committed since it began"
  [db conn-state]
  (let [{:keys [tx base]} @conn-state
        committed @(:state db)]
    (when-not (identical? base committed)
      (let [merged (locking (:lock db) (engine/merge-db base tx committed))]
        (swap! conn-state assoc :tx merged :base committed)))))

(defn- in-transaction?
  [s]
  (or (not (:auto-commit s)) (:explicit s)))

(defn- end-tx!
  [_db conn-state]
  (swap! conn-state assoc :tx nil :base nil :tx-now nil :aborted false :explicit false :savepoints []))

(defn- end-settings!
  "SET LOCAL ends with the transaction; a rollback also undoes SET"
  [conn-state rolled-back]
  (swap! (:session @conn-state)
         (fn [ss]
           (cond-> (dissoc ss :local-path :tx-settings)
             (and rolled-back (:tx-settings ss)) (-> (dissoc :path) (merge (:tx-settings ss)))))))

(defn- commit!
  "applies the transaction's changes on top of whatever committed since it began"
  [db conn-state]
  (locking conn-state
    (let [aborted (:aborted @conn-state)]
      (try
        (locking (:lock db)
          (let [{:keys [tx base]} @conn-state]
            (when (and tx (not aborted))
              (reset! (:state db) (engine/merge-db base tx @(:state db))))))
        (finally
          (end-settings! conn-state aborted)
          (end-tx! db conn-state))))))

(defn- rollback!
  [db conn-state]
  (locking conn-state
    (end-settings! conn-state true)
    (end-tx! db conn-state)))

(defn- set-path!
  "SET search_path. inside a transaction the value before the first SET is kept
  for rollback"
  [conn-state {:keys [local path]}]
  (let [s @conn-state
        path (or path names/default-path)]
    (if (in-transaction? s)
      (do (when (:aborted s)
            (err/throw! "25P02" "current transaction is aborted, commands ignored until end of transaction block"))
          (swap! (:session s)
                 (fn [ss]
                   (cond-> (if (contains? ss :tx-settings) ss (assoc ss :tx-settings (select-keys ss [:path])))
                     local (assoc :local-path path)
                     (not local) (assoc :path path :local-path nil)))))
      ;; SET LOCAL outside a transaction only warns
      (when-not local
        (swap! (:session s) assoc :path path)))))

(defn- savepoint-index
  "the newest savepoint with name; a missing one aborts the transaction"
  [conn-state name]
  (let [sps (:savepoints @conn-state)]
    (or (last (keep-indexed (fn [i sp] (when (= name (:name sp)) i)) sps))
        (do (swap! conn-state assoc :aborted true)
            (err/throw! "3B001" "savepoint \"%s\" does not exist" name)))))

(defn- savepoint!
  [db conn-state name]
  (let [s @conn-state]
    (when-not (in-transaction? s)
      (err/throw! "25P01" "SAVEPOINT can only be used in transaction blocks"))
    (when (:aborted s)
      (err/throw! "25P02" "current transaction is aborted, commands ignored until end of transaction block"))
    (ensure-tx! db conn-state)
    (swap! conn-state (fn [s] (update s :savepoints (fnil conj []) {:name name :tx (:tx s) :base (:base s)
                                                                    :settings (select-keys @(:session s) [:path :local-path])})))))

(defn- rollback-to!
  [conn-state name]
  (when-not (in-transaction? @conn-state)
    (err/throw! "25P01" "ROLLBACK TO SAVEPOINT can only be used in transaction blocks"))
  (let [i (savepoint-index conn-state name)]
    (swap! conn-state (fn [s]
                        (let [sps (:savepoints s)]
                          (swap! (:session s) #(-> % (dissoc :path :local-path) (merge (:settings (sps i)))))
                          (assoc s :tx (:tx (sps i)) :base (:base (sps i)) :savepoints (subvec sps 0 (inc i)) :aborted false))))))

(defn- release!
  [conn-state name]
  (let [s @conn-state]
    (when-not (in-transaction? s)
      (err/throw! "25P01" "RELEASE SAVEPOINT can only be used in transaction blocks"))
    (when (:aborted s)
      (err/throw! "25P02" "current transaction is aborted, commands ignored until end of transaction block")))
  (let [i (savepoint-index conn-state name)]
    (swap! conn-state update :savepoints subvec 0 i)))

(def ^:private control-ops #{:begin :commit :rollback :savepoint :release :rollback-to :set :set-path})

(defn- control!
  "transaction control written as sql"
  [db conn-state stmt]
  (locking conn-state
    (when (:closed @conn-state)
      (err/throw! "08003" "This connection has been closed."))
    (case (:op stmt)
    ;; begin inside a transaction only warns in postgres
      :begin (when-not (in-transaction? @conn-state) (swap! conn-state assoc :explicit true))
      :commit (commit! db conn-state)
      :rollback (rollback! db conn-state)
      :savepoint (savepoint! db conn-state (:name stmt))
      :release (release! conn-state (:name stmt))
      :rollback-to (rollback-to! conn-state (:name stmt))
      :set-path (set-path! conn-state stmt)
      :set nil)))

(defn- run-work
  "applies (work db now) for a connection. autocommit work applies to the shared db
  atomically; inside a transaction it applies to the connection's working copy.
  locked per connection like pgjdbc, which runs one statement at a time per
  connection, so threads sharing it lose no work"
  [db conn-state work]
  (locking conn-state
    (let [{:keys [closed auto-commit aborted explicit]} @conn-state]
      (when closed
        (err/throw! "08003" "This connection has been closed."))
      (if (and auto-commit (not explicit))
        (locking (:lock db)
          (let [res (work @(:state db) (now-ts))]
            (reset! (:state db) (:db res))
            res))
        (do
          (when aborted
            (err/throw! "25P02" "current transaction is aborted, commands ignored until end of transaction block"))
          (ensure-tx! db conn-state)
          (try
            (rebase! db conn-state)
            (let [{:keys [tx tx-now]} @conn-state
                  res (work tx tx-now)]
              (swap! conn-state assoc :tx (:db res))
              res)
            (catch SQLException e
              (swap! conn-state assoc :aborted true)
              (throw e))))))))

(defn- run-statement
  [db conn-state stmt params return-keys untyped]
  (run-work db conn-state
            (fn [state now] (engine/execute state stmt {:params params :untyped untyped :now now :return-keys return-keys :session (:session @conn-state)}))))

(defn- run-batch
  "runs every entry in one implicit transaction, like pgjdbc's single sync per batch"
  [db conn-state entries return-keys]
  (run-work db conn-state
            (fn [state now]
              (reduce (fn [{:keys [db results]} [i [sql stmt params untyped]]]
                        (let [rk (when (#{:insert :update :delete} (:op stmt)) return-keys)
                              res (try
                                    (let [res (engine/execute db stmt {:params params :untyped untyped :now now :return-keys rk :session (:session @conn-state)})]
                                      (when (and (:result-set res) (not rk))
                                        (err/throw! "0100E" "A result was returned when none was expected."))
                                      res)
                                    (catch SQLException e
                                      (throw (doto (BatchUpdateException.
                                                    (str "Batch entry " i " " sql " was aborted: " (.getMessage e)
                                                         "  Call getNextException to see other errors in the batch.")
                                                    (.getSQLState e)
                                                    (int-array (count entries) Statement/EXECUTE_FAILED))
                                               (.setNextException e)))))]
                          {:db (:db res) :results (conj results res)}))
                      {:db state :results []}
                      (map-indexed vector entries)))))

(defn- statement
  ^PreparedStatement [^Connection conn db conn-state ^String sql opts]
  (let [prepared (when sql (parse/parse sql))
        params (atom {})
        ;; parameter indexes sent without a type, as pgjdbc does for setObject with Types.OTHER
        untyped (atom {})
        current (atom nil)
        closed (atom false)
        check-open (fn [] (when @closed (err/throw! "55000" "This statement has been closed.")))
        close-rs (fn [] (when-let [^ResultSet rs (:rs @current)] (.close rs)))
        set-param (fn [i v]
                    (check-open)
                    (when-not (<= 1 i (:param-count prepared 0))
                      (err/throw! "22023" "The column index is out of range: %d, number of columns: %d." i (:param-count prepared 0)))
                    (let [v (param-value v)]
                      ;; rejects classes pgjdbc can't send
                      (types/value-type v)
                      (swap! untyped dissoc i)
                      (swap! params assoc i v)))
        set-other (fn [i v]
                    (set-param i (some-> v str))
                    (when (some? v) (swap! untyped assoc i :unknown)))
        ;; pgjdbc converts a java.util.Date by the target type: timestamps and dates
        ;; bind as such, strings and OTHER send its toString text
        set-typed (fn [i v t]
                    (if (and (instance? java.util.Date v)
                             (not (instance? Timestamp v)) (not (instance? java.sql.Date v)) (not (instance? java.sql.Time v)))
                      (let [ms (.getTime ^java.util.Date v)]
                        (condp = (int t)
                          java.sql.Types/TIMESTAMP (set-param i (Timestamp. ms))
                          java.sql.Types/DATE (set-param i (java.sql.Date. ms))
                          java.sql.Types/OTHER (set-other i (str v))
                          java.sql.Types/TIMESTAMP_WITH_TIMEZONE
                          (throw (SQLException. "Cannot cast an instance of java.util.Date to type Types.TIMESTAMP_WITH_TIMEZONE" "07006"))
                          (if (#{java.sql.Types/VARCHAR java.sql.Types/CHAR java.sql.Types/LONGVARCHAR} (int t))
                            (set-param i (str v))
                            (set-param i v))))
                      (if (and (= t java.sql.Types/OTHER) (string? v)) (set-other i v) (set-param i v))))
        return-keys-for (fn [stmt] (when (#{:insert :update :delete} (:op stmt)) (:return-keys opts)))
        to-result (fn [this stmt res]
                    (let [rs (some->> (:result-set res) (result-set this))]
                      (if (return-keys-for stmt)
                        {:keys rs :update-count (:update-count res)}
                        {:rs rs :update-count (if rs -1 (:update-count res 0))})))
        run-one (fn [this stmt]
                  (if (control-ops (:op stmt))
                    (do (control! db conn-state stmt) {:update-count 0})
                    (to-result this stmt (run-statement db conn-state stmt @params (return-keys-for stmt) @untyped))))
        run (fn [this stmt]
              (check-open)
              (close-rs)
              (doseq [i (range 1 (inc (:param-count stmt)))]
                (when-not (contains? @params i)
                  (err/throw! "22023" "No value specified for parameter %d." i)))
              (let [stmts (if (= :script (:op stmt)) (:statements stmt) [stmt])
                    results (if (and (next stmts) (not-any? (comp control-ops :op) stmts))
                              ;; a script without transaction control runs atomically, like one simple query
                              (let [ps @params
                                    {:keys [results]} (run-work db conn-state
                                                                (fn [state now]
                                                                  (reduce (fn [acc s]
                                                                            (let [res (engine/execute (:db acc) s {:params ps :untyped @untyped :now now :return-keys (return-keys-for s) :session (:session @conn-state)})]
                                                                              {:db (:db res) :results (conj (:results acc) res)}))
                                                                          {:db state :results []}
                                                                          stmts)))]
                                (mapv #(to-result this %1 %2) stmts results))
                              (mapv #(run-one this %) stmts))]
                (reset! current (assoc (first results) :more (rest results)))
                (boolean (:rs @current))))
        more-results (fn []
                       (close-rs)
                       (swap! current (fn [{:keys [more]}]
                                        (if (seq more)
                                          (assoc (first more) :more (rest more))
                                          {:update-count -1})))
                       (boolean (:rs @current)))
        prepared! (fn [] (or prepared (err/throw! "42601" "statement has no sql to execute")))
        batch (atom [])
        add-batch (fn [sql stmt]
                    (check-open)
                    (doseq [i (range 1 (inc (:param-count stmt)))]
                      (when-not (contains? @params i)
                        (err/throw! "22023" "No value specified for parameter %d." i)))
                    (swap! batch conj [sql stmt @params @untyped]))
        run-batch! (fn [this]
                     (check-open)
                     (close-rs)
                     (let [entries @batch
                           _ (reset! batch [])
                           {:keys [results]} (if (seq entries)
                                               (run-batch db conn-state entries (:return-keys opts))
                                               {:results []})
                           key-rows (when (:return-keys opts)
                                      (keep :result-set results))]
                       (reset! current {:keys (when (seq key-rows)
                                                (result-set this {:columns (:columns (first key-rows))
                                                                  :rows (vec (mapcat :rows key-rows))}))
                                        :update-count -1})
                       (mapv #(:update-count % 0) results)))
        query (fn [this stmt]
                (run this stmt)
                (when (seq (:more @current))
                  (err/throw! "0100E" "Multiple ResultSets were returned by the query."))
                (or (:rs @current) (err/throw! "02000" "No results were returned by the query.")))
        run-update (fn [this stmt]
                     (run this stmt)
                     (max 0 (:update-count @current)))]
    (reify PreparedStatement
      (^boolean execute [this] (run this (prepared!)))
      (^ResultSet executeQuery [this] (query this (prepared!)))
      (^int executeUpdate [this] (int (run-update this (prepared!))))
      (^long executeLargeUpdate [this] (long (run-update this (prepared!))))
      (^boolean execute [this ^String s] (run this (parse/parse s)))
      (^ResultSet executeQuery [this ^String s] (query this (parse/parse s)))
      (^int executeUpdate [this ^String s] (int (run-update this (parse/parse s))))
      (getResultSet [_] (:rs @current))
      (getParameterMetaData [_] (check-open) (parameter-meta db conn-state prepared))
      (getUpdateCount [_] (int (:update-count @current -1)))
      (getLargeUpdateCount [_] (long (:update-count @current -1)))
      (^boolean getMoreResults [_] (more-results))
      (^boolean getMoreResults [_ ^int _] (more-results))
      (getGeneratedKeys [this] (or (:keys @current) (result-set this {:columns [] :rows []})))
      (clearParameters [_] (reset! params {}) (reset! untyped {}))
      (^void addBatch [_] (add-batch sql (prepared!)))
      (^void addBatch [_ ^String s] (add-batch s (parse/parse s)))
      (clearBatch [_] (reset! batch []))
      (executeBatch [this] (int-array (run-batch! this)))
      (executeLargeBatch [this] (long-array (run-batch! this)))
      (^void setObject [_ ^int i ^Object v] (set-param i v))
      (^void setObject [_ ^int i ^Object v ^int t] (set-typed i v t))
      (^void setObject [_ ^int i ^Object v ^int t ^int _] (set-typed i v t))
      (^void setNull [_ ^int i ^int _] (set-param i nil))
      (^void setNull [_ ^int i ^int _ ^String _] (set-param i nil))
      (setString [_ i v] (set-param i v))
      (setBytes [_ i v] (set-param i v))
      (setInt [_ i v] (set-param i (Integer/valueOf v)))
      (setLong [_ i v] (set-param i (Long/valueOf v)))
      (setShort [_ i v] (set-param i (Short/valueOf v)))
      (setBoolean [_ i v] (set-param i (Boolean/valueOf v)))
      (setDouble [_ i v] (set-param i (Double/valueOf v)))
      (setFloat [_ i v] (set-param i (Float/valueOf v)))
      (setBigDecimal [_ i v] (set-param i v))
      (^void setTimestamp [_ ^int i ^Timestamp v] (set-param i v))
      (^void setDate [_ ^int i ^java.sql.Date v] (set-param i v))
      (^void setArray [_ ^int i ^java.sql.Array v] (set-param i v))
      (close [_] (close-rs) (reset! closed true))
      (isClosed [_] @closed)
      (getConnection [_] conn)
      (setFetchSize [_ _])
      (getFetchSize [_] 0)
      (setMaxRows [_ _])
      (getMaxRows [_] 0)
      (setQueryTimeout [_ _])
      (getQueryTimeout [_] 0)
      (setEscapeProcessing [_ _])
      (setPoolable [_ _])
      (isPoolable [_] false)
      (closeOnCompletion [_])
      (isCloseOnCompletion [_] false)
      (cancel [_])
      (getWarnings [_] nil)
      (clearWarnings [_])
      (getResultSetType [_] ResultSet/TYPE_FORWARD_ONLY)
      (getResultSetConcurrency [_] ResultSet/CONCUR_READ_ONLY)
      (getResultSetHoldability [_] ResultSet/HOLD_CURSORS_OVER_COMMIT)
      (unwrap [this iface] (unwrap this iface))
      (isWrapperFor [this iface] (instance? iface this)))))

;; connections

(defn- jdbc-savepoint
  ^java.sql.Savepoint [id name]
  (reify java.sql.Savepoint
    (getSavepointId [_]
      (if id (int id) (err/throw! "25000" "Cannot retrieve the id of a named savepoint.")))
    (getSavepointName [_]
      (or name (err/throw! "25000" "Cannot retrieve the name of an unnamed savepoint.")))))

(defn- savepoint-name
  [^java.sql.Savepoint sp]
  (try (.getSavepointName sp)
       (catch SQLException _ (str "JDBC_SAVEPOINT_" (.getSavepointId sp)))))

(defn- meta-query
  "runs a metadata query on the connection, adding a LIKE condition for each pattern given"
  ^ResultSet [^Connection conn select conditions order-by]
  (let [conditions (remove (comp nil? second) conditions)
        sql (str select " where true"
                 (apply str (map #(str " and " (first %)) conditions))
                 " order by " order-by)
        ps (.prepareStatement conn sql)]
    (doseq [[i [_ v]] (map-indexed vector conditions)]
      (.setObject ps (int (inc i)) v))
    (.executeQuery ps)))

(def ^:private null-text "cast(null as text)")

(def ^:private jdbc-type-sql
  (str "case when data_type = 'ARRAY' then " java.sql.Types/ARRAY
       " when data_type = 'USER-DEFINED' then " java.sql.Types/VARCHAR
       " else case udt_name"
       (apply str (for [[n t] {"int2" java.sql.Types/SMALLINT "int4" java.sql.Types/INTEGER "int8" java.sql.Types/BIGINT
                               "numeric" java.sql.Types/NUMERIC "float4" java.sql.Types/REAL "float8" java.sql.Types/DOUBLE
                               "text" java.sql.Types/VARCHAR "varchar" java.sql.Types/VARCHAR "bpchar" java.sql.Types/CHAR
                               "bool" java.sql.Types/BIT "date" java.sql.Types/DATE "timestamp" java.sql.Types/TIMESTAMP
                               "timestamptz" java.sql.Types/TIMESTAMP}]
                    (str " when '" n "' then " t)))
       " else " java.sql.Types/OTHER " end end"))

(defn- database-meta
  ^java.sql.DatabaseMetaData [^Connection conn db]
  (reify java.sql.DatabaseMetaData
    (getTables [_ _ schema-pattern table-pattern table-types]
      (let [kind "case table_type when 'BASE TABLE' then 'TABLE' else table_type end"]
        (meta-query conn
                    (str "select " null-text " as \"TABLE_CAT\", table_schema as \"TABLE_SCHEM\", table_name as \"TABLE_NAME\", "
                         kind " as \"TABLE_TYPE\", " null-text " as \"REMARKS\", " null-text " as \"TYPE_CAT\", "
                         null-text " as \"TYPE_SCHEM\", " null-text " as \"TYPE_NAME\", " null-text " as \"SELF_REFERENCING_COL_NAME\", "
                         null-text " as \"REF_GENERATION\" from information_schema.tables")
                    [["table_schema like ?" schema-pattern]
                     ["table_name like ?" table-pattern]
                     [(str kind " = any(?)") (some-> table-types vec (#(.createArrayOf conn "text" (to-array %))))]]
                    "\"TABLE_TYPE\", \"TABLE_SCHEM\", \"TABLE_NAME\"")))
    (getColumns [_ _ schema-pattern table-pattern column-pattern]
      (meta-query conn
                  (str "select " null-text " as \"TABLE_CAT\", table_schema as \"TABLE_SCHEM\", table_name as \"TABLE_NAME\", "
                       "column_name as \"COLUMN_NAME\", " jdbc-type-sql " as \"DATA_TYPE\", "
                       "case when column_default like 'nextval(%' and udt_name = 'int4' then 'serial' "
                       "when column_default like 'nextval(%' and udt_name = 'int8' then 'bigserial' else udt_name end as \"TYPE_NAME\", "
                       "coalesce(character_maximum_length, numeric_precision, 2147483647) as \"COLUMN_SIZE\", "
                       "cast(null as int) as \"BUFFER_LENGTH\", coalesce(numeric_scale, 0) as \"DECIMAL_DIGITS\", "
                       "coalesce(numeric_precision_radix, 10) as \"NUM_PREC_RADIX\", "
                       "case is_nullable when 'YES' then 1 else 0 end as \"NULLABLE\", " null-text " as \"REMARKS\", "
                       "column_default as \"COLUMN_DEF\", cast(null as int) as \"SQL_DATA_TYPE\", cast(null as int) as \"SQL_DATETIME_SUB\", "
                       "character_maximum_length as \"CHAR_OCTET_LENGTH\", ordinal_position as \"ORDINAL_POSITION\", "
                       "is_nullable as \"IS_NULLABLE\", " null-text " as \"SCOPE_CATALOG\", " null-text " as \"SCOPE_SCHEMA\", "
                       null-text " as \"SCOPE_TABLE\", cast(null as smallint) as \"SOURCE_DATA_TYPE\", "
                       "case when column_default like 'nextval(%' or is_identity = 'YES' then 'YES' else 'NO' end as \"IS_AUTOINCREMENT\", "
                       "'NO' as \"IS_GENERATEDCOLUMN\" from information_schema.columns")
                  [["table_schema like ?" schema-pattern]
                   ["table_name like ?" table-pattern]
                   ["column_name like ?" column-pattern]]
                  "\"TABLE_SCHEM\", \"TABLE_NAME\", \"ORDINAL_POSITION\""))
    (getPrimaryKeys [_ _ schema table]
      (meta-query conn
                  (str "select " null-text " as \"TABLE_CAT\", k.table_schema as \"TABLE_SCHEM\", k.table_name as \"TABLE_NAME\", "
                       "k.column_name as \"COLUMN_NAME\", cast(k.ordinal_position as smallint) as \"KEY_SEQ\", "
                       "k.constraint_name as \"PK_NAME\" from information_schema.key_column_usage k "
                       "join information_schema.table_constraints c on c.constraint_name = k.constraint_name and c.table_name = k.table_name "
                       "and c.table_schema = k.table_schema "
                       "and c.constraint_type = 'PRIMARY KEY'")
                  [["k.table_schema = ?" schema]
                   ["k.table_name = ?" table]]
                  "\"COLUMN_NAME\""))
    (getSchemas [_]
      (meta-query conn "select schema_name as \"TABLE_SCHEM\", catalog_name as \"TABLE_CATALOG\" from information_schema.schemata"
                  [] "\"TABLE_SCHEM\""))
    (getSchemas [_ _ schema-pattern]
      (meta-query conn "select schema_name as \"TABLE_SCHEM\", catalog_name as \"TABLE_CATALOG\" from information_schema.schemata"
                  [["schema_name like ?" schema-pattern]] "\"TABLE_SCHEM\""))
    (getCatalogs [_]
      (meta-query conn "select current_database() as \"TABLE_CAT\"" [] "1"))
    (getTableTypes [_]
      (meta-query conn "select * from (values ('TABLE'), ('VIEW')) t (\"TABLE_TYPE\")" [] "1"))
    (getConnection [_] conn)
    (getURL [_] (str "jdbc:pg-tester:" (:name db)))
    (getUserName [_] "postgres")
    (getDatabaseProductName [_] "PostgreSQL")
    (getDatabaseProductVersion [_] "17.0")
    (getDatabaseMajorVersion [_] 17)
    (getDatabaseMinorVersion [_] 0)
    (getDriverName [_] "pg-tester")
    (getDriverVersion [_] "0.1")
    (getDriverMajorVersion [_] 0)
    (getDriverMinorVersion [_] 1)
    (getJDBCMajorVersion [_] 4)
    (getJDBCMinorVersion [_] 2)
    (getIdentifierQuoteString [_] "\"")
    (getSearchStringEscape [_] "\\")
    (getSQLKeywords [_] "")
    (getExtraNameCharacters [_] "")
    (getCatalogSeparator [_] ".")
    (getCatalogTerm [_] "database")
    (getSchemaTerm [_] "schema")
    (getMaxColumnNameLength [_] 63)
    (getMaxTableNameLength [_] 63)
    (getDefaultTransactionIsolation [_] Connection/TRANSACTION_READ_COMMITTED)
    (isReadOnly [_] false)
    (nullsAreSortedHigh [_] true)
    (storesLowerCaseIdentifiers [_] true)
    (storesUpperCaseIdentifiers [_] false)
    (storesMixedCaseIdentifiers [_] false)
    (storesMixedCaseQuotedIdentifiers [_] false)
    (supportsMixedCaseIdentifiers [_] false)
    (supportsMixedCaseQuotedIdentifiers [_] true)
    (supportsTransactions [_] true)
    (supportsTransactionIsolationLevel [_ level] (= level Connection/TRANSACTION_READ_COMMITTED))
    (supportsSavepoints [_] true)
    (supportsBatchUpdates [_] true)
    (supportsGetGeneratedKeys [_] true)
    (supportsMultipleResultSets [_] true)
    (supportsResultSetType [_ t] (= t ResultSet/TYPE_FORWARD_ONLY))
    (supportsResultSetConcurrency [_ t c] (and (= t ResultSet/TYPE_FORWARD_ONLY) (= c ResultSet/CONCUR_READ_ONLY)))
    (supportsAlterTableWithAddColumn [_] true)
    (supportsAlterTableWithDropColumn [_] true)
    (supportsUnion [_] true)
    (supportsUnionAll [_] true)
    (supportsOuterJoins [_] true)
    (supportsFullOuterJoins [_] true)
    (supportsSchemasInTableDefinitions [_] true)
    (supportsDataDefinitionAndDataManipulationTransactions [_] true)
    (dataDefinitionCausesTransactionCommit [_] false)
    (usesLocalFiles [_] false)
    (unwrap [this iface] (unwrap this iface))
    (isWrapperFor [this iface] (instance? iface this))))

(defn connection
  ^Connection [db]
  (let [conn-state (atom {:auto-commit true :closed false :savepoints [] :session (atom {})})
        savepoint-ids (atom 0)
        check-savepoints (fn []
                           (when (:closed @conn-state)
                             (err/throw! "08003" "This connection has been closed."))
                           (when (:auto-commit @conn-state)
                             (err/throw! "25P01" "Cannot establish a savepoint in auto-commit mode.")))]
    (reify Connection
      (^PreparedStatement prepareStatement [this ^String sql]
        (statement this db conn-state sql {}))
      (^PreparedStatement prepareStatement [this ^String sql ^int auto-keys]
        (statement this db conn-state sql {:return-keys (= auto-keys Statement/RETURN_GENERATED_KEYS)}))
      (^PreparedStatement prepareStatement [this ^String sql ^"[Ljava.lang.String;" cols]
        (statement this db conn-state sql {:return-keys (vec cols)}))
      (^PreparedStatement prepareStatement [this ^String sql ^int _ ^int _]
        (statement this db conn-state sql {}))
      (^PreparedStatement prepareStatement [this ^String sql ^int _ ^int _ ^int _]
        (statement this db conn-state sql {}))
      (^Statement createStatement [this]
        (statement this db conn-state nil {}))
      (^Statement createStatement [this ^int _ ^int _]
        (statement this db conn-state nil {}))
      (createArrayOf [_ type-name elements]
        (let [elem (or (get types/type-names (str/lower-case type-name))
                       (err/throw! "42704" "Unable to find server array type for provided name %s." type-name))]
          (sql-array elem (types/coerce (mapv param-value elements) (types/array-of elem) nil))))
      (getAutoCommit [_] (:auto-commit @conn-state))
      (setAutoCommit [_ v]
        (locking conn-state
          (when (and v (not (:auto-commit @conn-state)))
            (commit! db conn-state))
          (swap! conn-state assoc :auto-commit v)))
      (commit [_] (commit! db conn-state))
      (^void rollback [_] (rollback! db conn-state))
      (^java.sql.Savepoint setSavepoint [_]
        (check-savepoints)
        (let [id (swap! savepoint-ids inc)]
          (locking conn-state (savepoint! db conn-state (str "JDBC_SAVEPOINT_" id)))
          (jdbc-savepoint id nil)))
      (^java.sql.Savepoint setSavepoint [_ ^String name]
        (check-savepoints)
        (locking conn-state (savepoint! db conn-state name))
        (jdbc-savepoint nil name))
      (^void rollback [_ ^java.sql.Savepoint sp]
        (check-savepoints)
        (locking conn-state (rollback-to! conn-state (savepoint-name sp))))
      (releaseSavepoint [_ sp]
        (check-savepoints)
        (locking conn-state (release! conn-state (savepoint-name sp))))
      (close [_] (locking conn-state (rollback! db conn-state) (swap! conn-state assoc :closed true)))
      (isClosed [_] (:closed @conn-state))
      (isValid [_ _] (not (:closed @conn-state)))
      (getTransactionIsolation [_] Connection/TRANSACTION_READ_COMMITTED)
      (setTransactionIsolation [_ _])
      (isReadOnly [_] false)
      (setReadOnly [_ _])
      (getHoldability [_] ResultSet/HOLD_CURSORS_OVER_COMMIT)
      (setHoldability [_ _])
      (getMetaData [this] (database-meta this db))
      (getSchema [this]
        (with-open [rs (.executeQuery (.prepareStatement this "select current_schema()"))]
          (when (.next rs) (.getString rs 1))))
      (setSchema [this schema]
        (with-open [ps (.prepareStatement this (str "set search_path to " (names/quote-ident schema)))]
          (.execute ps)))
      (getCatalog [_] (:name db))
      (setCatalog [_ _])
      (nativeSQL [_ sql] sql)
      (getWarnings [_] nil)
      (clearWarnings [_])
      (unwrap [this iface] (unwrap this iface))
      (isWrapperFor [this iface] (instance? iface this)))))

(defn datasource
  ^DataSource [db]
  (reify DataSource
    (^Connection getConnection [_] (connection db))
    (^Connection getConnection [_ ^String _ ^String _] (connection db))
    (getLoginTimeout [_] 0)
    (setLoginTimeout [_ _])
    (getLogWriter [_] nil)
    (setLogWriter [_ _])
    (getParentLogger [_] (throw (SQLFeatureNotSupportedException.)))
    (unwrap [this iface] (unwrap this iface))
    (isWrapperFor [this iface] (instance? iface this))))
