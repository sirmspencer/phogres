(ns pg-tester.harness
  "runs the same work against real postgres and pg-tester and compares results.
  real postgres comes from bin/pg-cluster; each test gets its own schema."
  (:require [clojure.string :as str]
            [clojure.test :refer [is]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [java.sql SQLException]))

(def pg-spec
  {:dbtype "postgresql"
   :host "localhost"
   :port (parse-long (or (System/getenv "PG_TESTER_PORT") "54329"))
   :dbname "pg_tester"
   :user "postgres"})

(defn- pg-connection
  []
  (try
    (jdbc/get-connection pg-spec)
    (catch SQLException e
      (throw (ex-info "comparison postgres is not reachable, run bin/pg-cluster start" {:spec pg-spec} e)))))

(defn with-pg
  [f]
  (let [schema (str "t_" (str/replace (str (random-uuid)) "-" ""))]
    (with-open [^java.sql.Connection con (pg-connection)]
      (jdbc/execute! con [(str "create schema " schema)])
      (jdbc/execute! con [(str "set search_path to " schema)])
      (try
        (f con)
        (finally
          (when-not (.getAutoCommit con)
            (.rollback con)
            (.setAutoCommit con true))
          (jdbc/execute! con [(str "drop schema " schema " cascade")]))))))

(def ^:private clean-public
  "drops everything a schema test left in postgres's public schema"
  (str "do $$ declare r record; begin "
       "for r in select format('drop %s if exists public.%I cascade', "
       "case c.relkind when 'v' then 'view' when 'S' then 'sequence' else 'table' end, c.relname) as cmd "
       "from pg_class c join pg_namespace n on n.oid = c.relnamespace "
       "where n.nspname = 'public' and c.relkind in ('r', 'v', 'S') loop execute r.cmd; end loop; "
       "for r in select format('drop type if exists public.%I cascade', t.typname) as cmd "
       "from pg_type t join pg_namespace n on n.oid = t.typnamespace "
       "where n.nspname = 'public' and t.typtype = 'e' loop execute r.cmd; end loop; end $$"))

(defn with-pg-schemas
  "runs (f con) against postgres with the default search_path, for tests that create
  schemas. the named schemas and anything in public are dropped before and after"
  [schemas f]
  (with-open [^java.sql.Connection con (pg-connection)]
    (let [clean (fn []
                  (doseq [s schemas]
                    (jdbc/execute! con [(str "drop schema if exists " s " cascade")]))
                  (jdbc/execute! con [clean-public]))]
      (clean)
      (try
        (f con)
        (finally
          (when-not (.getAutoCommit con)
            (.rollback con)
            (.setAutoCommit con true))
          (jdbc/execute! con ["rollback"])
          (jdbc/execute! con ["reset search_path"])
          (clean))))))

(def impls
  "the pg-tester implementations every comparison runs against"
  [["java" #(io.github.sirmspencer.phogres.Phogres/dataSource)]])

(defn with-fake
  "runs (f con) against a fresh database of the given implementation"
  [datasource f]
  (with-open [con (jdbc/get-connection (datasource))]
    (f con)))

(defn- describe
  "keeps the class next to each value so Integer vs Long differences are caught"
  [v]
  (cond
    (map? v) (update-vals v describe)
    (vector? v) (mapv describe v)
    (keyword? v) v
    (nil? v) nil
    ;; byte arrays compare by identity, so compare contents
    (bytes? v) ["bytes" (vec v)]
    ;; pgjdbc's PgArray and pg-tester's array differ in class, so compare contents
    (instance? java.sql.Array v) ["Array" (.getBaseTypeName ^java.sql.Array v)
                                  (describe (vec (map #(if (and (some? %) (.isArray (class %))) (vec %) %)
                                                      (seq ^objects (.getArray ^java.sql.Array v)))))]
    :else [(.getSimpleName (class v)) v]))

(defn q
  "executes one step and returns a comparable result, or {:error sqlstate}.
  a step is a sql vector, or {:sql [...] :opts {...}}"
  [con step]
  (let [{:keys [sql opts]} (if (map? step) step {:sql step})]
    (try
      (describe (jdbc/execute! con sql (merge {:builder-fn rs/as-arrays} opts)))
      (catch SQLException e
        {:error (.getSQLState e)}))))

(defn same
  "runs (f con) against postgres and each pg-tester implementation, asserting equal
  results. returns the clojure implementation's"
  [f]
  (let [expected (with-pg f)]
    (first (mapv (fn [[impl datasource]]
                   (let [actual (with-fake datasource f)]
                     (is (= expected actual) (str "implementation: " impl))
                     actual))
                 impls))))

(defn same-steps
  "runs steps in order on one connection per engine, asserting each step matches.
  with schemas, postgres runs with its default search_path and those schemas are
  dropped before and after"
  [steps & {:keys [schemas]}]
  (let [run (fn [con] (mapv #(q con %) steps))
        expected (if schemas (with-pg-schemas schemas run) (with-pg run))]
    (first (mapv (fn [[impl datasource]]
                   (let [actual (with-fake datasource run)]
                     (doseq [[step e a] (map vector steps expected actual)]
                       (is (= e a) (str "implementation: " impl ", step: " (pr-str step))))
                     actual))
                 impls))))
