(ns pg-tester.core-test
  "pg-tester behavior that does not need a comparison against postgres"
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs])
  (:import [pgtester PgTester]))

(def impls
  [{:name "java" :datasource #(PgTester/dataSource) :prefix PgTester/URL_PREFIX
    :reset #(PgTester/resetDb %) :drop-db #(PgTester/dropDb %)}])

(defmacro each-impl
  "runs body once per implementation, with binding bound to its entry in impls"
  [[binding] & body]
  `(doseq [impl# impls]
     (testing (:name impl#)
       (let [~binding impl#]
         ~@body))))

(deftest isolated-databases
  (each-impl [{:keys [datasource]}]
             (let [ds-a (datasource)
                   ds-b (datasource)]
               (jdbc/execute! ds-a ["create table t (x int)"])
               (is (= [] (jdbc/execute! ds-a ["select * from t"])))
               (is (thrown-with-msg? java.sql.SQLException #"does not exist"
                                     (jdbc/execute! ds-b ["select * from t"]))))))

(deftest shared-database
  (each-impl [{:keys [datasource]}]
             (testing "connections from one datasource share data"
               (let [ds (datasource)]
                 (jdbc/execute! ds ["create table t (x int)"])
                 (jdbc/execute! ds ["insert into t values (1)"])
                 (is (= [{:t/x 1}] (jdbc/execute! ds ["select * from t"])))))))

(deftest uncommitted-changes-are-private
  (each-impl [{:keys [datasource]}]
             (let [ds (datasource)]
               (jdbc/execute! ds ["create table t (x int)"])
               (with-open [writer (jdbc/get-connection ds)]
                 (.setAutoCommit writer false)
                 (jdbc/execute! writer ["insert into t values (1)"])
                 (is (= [{:t/x 1}] (jdbc/execute! writer ["select * from t"])))
                 (is (= [] (jdbc/execute! ds ["select * from t"])))
                 (.commit writer)
                 (is (= [{:t/x 1}] (jdbc/execute! ds ["select * from t"])))))))

(deftest sequences-survive-rollback
  (each-impl [{:keys [datasource]}]
             (let [ds (datasource)]
               (jdbc/execute! ds ["create table t (id serial)"])
               (jdbc/with-transaction [tx ds {:rollback-only true}]
                 (jdbc/execute! tx ["insert into t values (default)"]))
               (is (= [{:t/id 2}] (jdbc/execute! ds ["insert into t values (default) returning id"]))))))

(deftest unsupported-features-say-so
  (each-impl [{:keys [datasource]}]
             (let [ds (datasource)]
               (jdbc/execute! ds ["create table t (x int)"])
               (is (thrown-with-msg? java.sql.SQLException #"pg-tester does not support"
                                     (jdbc/execute! ds ["select x, sum(x) over (order by x rows between 1 preceding and current row exclude current row) from t"]))))))

(deftest jdbc-urls
  (each-impl [{:keys [prefix reset drop-db]}]
             (let [db-name (str "url_" (random-uuid))
                   url (str prefix ":" db-name)]
               (try
                 (testing "a named url shares one database"
                   (jdbc/execute! (jdbc/get-datasource {:jdbcUrl url}) ["create table t (x int)"])
                   (jdbc/execute! (jdbc/get-datasource {:jdbcUrl (str url "?ssl=false")}) ["insert into t values (1)"])
                   (is (= [{:t/x 1}] (jdbc/execute! (jdbc/get-datasource {:jdbcUrl url}) ["select * from t"]))))
                 (testing "an unnamed url is a fresh database"
                   (is (thrown? java.sql.SQLException
                                (jdbc/execute! (jdbc/get-datasource {:jdbcUrl (str prefix ":")}) ["select * from t"]))))
                 (testing "reset empties a named database"
                   (reset db-name)
                   (is (thrown? java.sql.SQLException
                                (jdbc/execute! (jdbc/get-datasource {:jdbcUrl url}) ["select * from t"]))))
                 (testing "other urls are left to other drivers"
                   (let [driver (java.sql.DriverManager/getDriver url)]
                     (is (not (.acceptsURL driver "jdbc:postgresql://localhost/x")))
                     (doseq [{other :prefix} impls :when (not= other prefix)]
                       (is (not (.acceptsURL driver (str other ":x"))) "the implementations' urls stay separate"))))
                 (finally
                   (drop-db db-name))))))

(deftest database-metadata
  (each-impl [{:keys [datasource]}]
             (let [ds (datasource)]
               (jdbc/execute! ds ["create table schema_migrations (id bigint primary key, applied timestamp, description varchar(64))"])
               (jdbc/execute! ds ["create view recent as select id from schema_migrations"])
               (with-open [con (jdbc/get-connection ds)]
                 (let [md (.getMetaData con)
                       rows (fn [rs] (vec (resultset-seq rs)))]
                   (is (= "PostgreSQL" (.getDatabaseProductName md)))
                   (is (= [{:table_schem "public" :table_name "schema_migrations" :table_type "TABLE"}]
                          (map #(select-keys % [:table_schem :table_name :table_type])
                               (rows (.getTables md nil nil "schema_migrations" (into-array String ["TABLE"]))))))
                   (is (= ["schema_migrations" "recent"] (map :table_name (rows (.getTables md nil "public" "%" nil)))))
                   (is (empty? (rows (.getTables md nil nil "missing" nil))))
                   (is (= [["id" java.sql.Types/BIGINT "int8" 0] ["applied" java.sql.Types/TIMESTAMP "timestamp" 1] ["description" java.sql.Types/VARCHAR "varchar" 1]]
                          (map (juxt :column_name :data_type :type_name :nullable) (rows (.getColumns md nil nil "schema_migrations" nil)))))
                   (is (= 64 (:column_size (first (rows (.getColumns md nil nil "schema_migrations" "description"))))))
                   (is (= [["id" 1 "schema_migrations_pkey"]] (map (juxt :column_name :key_seq :pk_name) (rows (.getPrimaryKeys md nil nil "schema_migrations")))))
                   (is (some #{"public"} (map :table_schem (rows (.getSchemas md))))))))))

(deftest schema-metadata
  (each-impl [{:keys [datasource]}]
             (let [ds (datasource)]
               (jdbc/execute! ds ["create schema app"])
               (jdbc/execute! ds ["create table app.accounts (id int primary key, email text)"])
               (jdbc/execute! ds ["create table accounts (id int primary key)"])
               (with-open [con (jdbc/get-connection ds)]
                 (let [md (.getMetaData con)
                       rows (fn [rs] (vec (resultset-seq rs)))]
                   (is (some #{"app"} (map :table_schem (rows (.getSchemas md)))))
                   (is (= ["app"] (map :table_schem (rows (.getSchemas md nil "ap%")))))
                   (is (= [["app" "accounts"] ["public" "accounts"]]
                          (map (juxt :table_schem :table_name) (rows (.getTables md nil nil "accounts" nil)))))
                   (is (= ["id" "email"] (map :column_name (rows (.getColumns md nil "app" "accounts" nil)))))
                   (is (= [["app" "id"]] (map (juxt :table_schem :column_name) (rows (.getPrimaryKeys md nil "app" "accounts")))))
                   (is (= "public" (.getSchema con)))
                   (.setSchema con "app")
                   (is (= "app" (.getSchema con)))
                   (is (= [{:email "test@example.com"}]
                          (do (jdbc/execute! con ["insert into accounts values (1, 'test@example.com')"])
                              (jdbc/execute! con ["select email from accounts"] {:builder-fn rs/as-unqualified-maps})))))))))

(defn- state-of
  [e]
  (some-> ^java.sql.SQLException (if (instance? java.sql.SQLException e) e (ex-cause e)) .getSQLState))

(defmacro sql-state
  [& body]
  `(try ~@body nil (catch Exception e# (state-of e#))))

(deftest concurrent-transactions
  (each-impl [{:keys [datasource]}]
             (let [ds (datasource)
                   q (fn [con sql & params] (jdbc/execute! con (into [sql] params)))
                   ids (fn [con] (mapv :t/id (q con "select id from t order by id")))]
               (jdbc/execute! ds ["create table t (id int primary key, v text, k int unique)"])
               (jdbc/execute! ds ["insert into t values (1, 'a', 10), (2, 'b', 20), (3, 'c', 30)"])
               (with-open [a (jdbc/get-connection ds) b (jdbc/get-connection ds)]
                 (testing "both transactions' inserts survive"
                   (.setAutoCommit a false)
                   (q a "insert into t values (4, 'd', 40)")
                   (q b "insert into t values (5, 'e', 50)")
                   (is (= [1 2 3 4 5] (ids a)) "read committed sees b's commit alongside its own insert")
                   (.commit a)
                   (is (= [1 2 3 4 5] (ids ds))))
                 (testing "updates to different rows merge"
                   (.setAutoCommit b false)
                   (q a "update t set v = 'a2' where id = 1")
                   (q b "update t set v = 'b2' where id = 2")
                   (.commit b)
                   (.commit a)
                   (is (= ["a2" "b2"] (mapv :t/v (q ds "select v from t where id in (1, 2) order by id")))))
                 (testing "updates to the same row conflict at commit"
                   (q a "update t set v = 'a3' where id = 1")
                   (q ds "update t set v = 'x' where id = 1")
                   (is (= "40001" (sql-state (.commit a))))
                   (is (= ["x"] (mapv :t/v (q ds "select v from t where id = 1")))))
                 (testing "concurrent duplicate keys fail at commit"
                   (q a "insert into t values (6, 'f', 60)")
                   (q ds "insert into t values (7, 'g', 60)")
                   (is (= "23505" (sql-state (.commit a))))
                   (is (= [1 2 3 4 5 7] (ids ds))))
                 (testing "schema changes conflict with concurrent writes"
                   (q a "alter table t add column extra int")
                   (q ds "insert into t values (8, 'h', 80)")
                   (is (= "40001" (sql-state (.commit a))))
                   (is (= [1 2 3 4 5 7 8] (ids ds))))
                 (testing "a parent deleted while a child insert is pending"
                   (q ds "create table c (id int, tid int references t (id))")
                   (q a "insert into c values (1, 8)")
                   (q ds "delete from t where id = 8")
                   (is (= "23503" (sql-state (.commit a))))
                   (is (empty? (q ds "select * from c"))))))))

(def ^:private dump
  "a small pg_dump script with made-up names, covering what restore skips and keeps"
  (str "--\n-- PostgreSQL database dump\n--\n\n\\restrict Abc123\n\n"
       "DROP DATABASE IF EXISTS shop;\n"
       "CREATE DATABASE shop WITH TEMPLATE = template0 ENCODING = 'UTF8';\n"
       "ALTER DATABASE shop OWNER TO owner_a;\n\n\\unrestrict Abc123\n\\connect shop\n\\restrict Abc123\n\n"
       "CREATE ROLE \"shop-testers-ro\" LOGIN;\n"
       "ALTER ROLE \"shop-testers-ro\" IN DATABASE shop SET statement_timeout TO '30000';\n"
       "GRANT USAGE ON SCHEMA public TO \"shop-testers-ro\";\n"
       "SET statement_timeout = 0;\nSELECT pg_catalog.set_config('search_path', '', false);\n"
       "CREATE SCHEMA sales;\nALTER SCHEMA sales OWNER TO owner_b;\n"
       "CREATE EXTENSION IF NOT EXISTS pgcrypto WITH SCHEMA public;\n"
       "CREATE FUNCTION sales.estimate(query text) RETURNS integer\n    LANGUAGE plpgsql\n    AS $$\nBEGIN\nRETURN 1; -- a ; inside the body\nEND;\n$$;\n"
       "ALTER FUNCTION sales.estimate(query text) OWNER TO owner_b;\n"
       "CREATE TABLE sales.daas (\n    id uuid NOT NULL,\n    name character varying(80) NOT NULL\n);\n"
       "ALTER TABLE sales.daas OWNER TO owner_b;\n"
       "COMMENT ON TABLE sales.daas IS 'one row; per device';\n"
       "CREATE SEQUENCE sales.daas_seq AS integer START WITH 1 INCREMENT BY 1 NO MINVALUE NO MAXVALUE CACHE 1;\n"
       "ALTER SEQUENCE sales.daas_seq OWNER TO owner_b;\n"
       "ALTER TABLE ONLY sales.daas\n    ADD CONSTRAINT daas_pk PRIMARY KEY (id);\n"
       "ALTER TABLE ONLY sales.daas\n    ADD CONSTRAINT daas_uq UNIQUE NULLS NOT DISTINCT (name);\n"
       "ALTER TABLE sales.daas ENABLE ROW LEVEL SECURITY;\n"
       "GRANT SELECT ON TABLE sales.daas TO owner_c;\nREVOKE ALL ON SCHEMA public FROM PUBLIC;\n"
       "ALTER DEFAULT PRIVILEGES FOR ROLE owner_b GRANT SELECT ON TABLES TO owner_c;\n"))

(deftest restore-pg-dump
  (let [ds (PgTester/dataSource)]
    (PgTester/restore ds dump)
    (testing "tables and constraints are created"
      (jdbc/execute! ds ["insert into sales.daas values ('00000000-0000-0000-0000-000000000001', 'd1')"])
      (is (thrown-with-msg? java.sql.SQLException #"duplicate key"
                            (jdbc/execute! ds ["insert into sales.daas values ('00000000-0000-0000-0000-000000000002', 'd1')"]))))
    (testing "functions are skipped, so calling one fails"
      (is (thrown-with-msg? java.sql.SQLException #"does not exist"
                            (jdbc/execute! ds ["select sales.estimate('x')"])))))
  (testing "a trigger is skipped with a warning"
    (let [err (java.io.ByteArrayOutputStream.)
          saved System/err]
      (System/setErr (java.io.PrintStream. err true))
      (try
        (PgTester/restore (PgTester/dataSource) "CREATE TABLE t (x int);\nCREATE TRIGGER tr BEFORE UPDATE ON t FOR EACH ROW EXECUTE FUNCTION f();\n")
        (finally (System/setErr saved)))
      (is (re-find #"skipped a trigger at line 2" (str err)))))
  (testing "a partition attach is restored, an index attach skipped"
    (let [ds (PgTester/dataSource)]
      (PgTester/restore ds (str "CREATE TABLE p (id int, flag boolean NOT NULL) PARTITION BY LIST (flag);\n"
                                "CREATE TABLE p_yes (id int, flag boolean NOT NULL);\n"
                                "CREATE INDEX p_id ON ONLY p USING btree (id);\n"
                                "CREATE INDEX p_yes_id ON p_yes USING btree (id);\n"
                                "ALTER TABLE ONLY p ATTACH PARTITION p_yes FOR VALUES IN (true);\n"
                                "ALTER INDEX p_id ATTACH PARTITION p_yes_id;\n"))
      (jdbc/execute! ds ["insert into p values (1, true)"])
      (is (= [1] (mapv :p_yes/id (jdbc/execute! ds ["select id from p_yes"]))))))
  (testing "a partitioned table as pg_dump writes it"
    (let [ds (PgTester/dataSource)
          q #(jdbc/execute! ds [%] {:builder-fn next.jdbc.result-set/as-unqualified-maps})]
      (PgTester/restore ds (str "CREATE SCHEMA shop;\n"
                                "CREATE TABLE shop.line (id integer NOT NULL, partitioned boolean NOT NULL, qty integer) PARTITION BY LIST (partitioned);\n"
                                "CREATE SEQUENCE shop.line_id_seq AS integer START WITH 1 INCREMENT BY 1 NO MINVALUE NO MAXVALUE CACHE 1;\n"
                                "ALTER SEQUENCE shop.line_id_seq OWNED BY shop.line.id;\n"
                                "CREATE TABLE shop.line_child (id integer NOT NULL, partitioned boolean NOT NULL, qty integer);\n"
                                "CREATE TABLE shop.line_rest (id integer NOT NULL, partitioned boolean NOT NULL, qty integer);\n"
                                "CREATE TABLE shop.note (line_id integer, partitioned boolean);\n"
                                "ALTER TABLE ONLY shop.line ATTACH PARTITION shop.line_child FOR VALUES IN (true);\n"
                                "ALTER TABLE ONLY shop.line ATTACH PARTITION shop.line_rest DEFAULT;\n"
                                "ALTER TABLE ONLY shop.line ALTER COLUMN id SET DEFAULT nextval('shop.line_id_seq'::regclass);\n"
                                "ALTER TABLE ONLY shop.line ADD CONSTRAINT line_pkey PRIMARY KEY (id, partitioned);\n"
                                "ALTER TABLE ONLY shop.line_child ADD CONSTRAINT line_child_pkey PRIMARY KEY (id, partitioned);\n"
                                "ALTER TABLE ONLY shop.line_rest ADD CONSTRAINT line_rest_pkey PRIMARY KEY (id, partitioned);\n"
                                "CREATE INDEX line_qty_idx ON ONLY shop.line USING btree (qty);\n"
                                "CREATE INDEX line_child_qty_idx ON shop.line_child USING btree (qty);\n"
                                "ALTER INDEX shop.line_pkey ATTACH PARTITION shop.line_child_pkey;\n"
                                "ALTER INDEX shop.line_qty_idx ATTACH PARTITION shop.line_child_qty_idx;\n"
                                "ALTER TABLE shop.note ADD CONSTRAINT note_line_fk FOREIGN KEY (line_id, partitioned) REFERENCES shop.line(id, partitioned);\n"))
      (q "insert into shop.line (partitioned, qty) values (true, 1), (false, 2), (true, 3)")
      (is (= [1 3] (mapv :id (q "select id from shop.line_child order by id"))))
      (is (= [2] (mapv :id (q "select id from shop.line_rest"))))
      (is (thrown-with-msg? java.sql.SQLException #"duplicate key"
                            (q "insert into shop.line_child values (1, true, 9)")))
      (q "insert into shop.note values (3, true)")
      (is (thrown-with-msg? java.sql.SQLException #"foreign key"
                            (q "insert into shop.note values (2, true)")))))
  (testing "COPY data is refused"
    (is (thrown-with-msg? java.sql.SQLException #"does not read COPY"
                          (PgTester/restore (PgTester/dataSource) "CREATE TABLE t (x int);\nCOPY t (x) FROM stdin;\n1\n\\.\n"))))
  (testing "a failing statement's line counts psql commands, comments and blank lines"
    (is (thrown-with-msg? java.sql.SQLException #"(?s)at line 7\n  in: select nope"
                          (PgTester/restore (PgTester/dataSource)
                                            (str "--\n-- a dump\n--\n\\connect shop\n"
                                                 "CREATE TABLE t (x int);\n\n/* note */ select nope;\n")))))
  (testing "restoreFile reads a dump file and names it in errors"
    (let [f (java.io.File/createTempFile "dump" ".sql")
          ds (PgTester/dataSource)]
      (try
        (spit f "CREATE TABLE t (x int);\nINSERT INTO t VALUES (1);\n")
        (PgTester/restoreFile ds (str f))
        (is (= [1] (mapv :t/x (jdbc/execute! ds ["select x from t"]))))
        (spit f "CREATE TABLE u (x int);\n\nselect nope;\n")
        (is (thrown-with-msg? java.sql.SQLException (re-pattern (str "at " (.getName f) ":3"))
                              (PgTester/restoreFile (PgTester/dataSource) (str f))))
        (finally (.delete f))))
    (is (thrown-with-msg? java.sql.SQLException #"cannot read"
                          (PgTester/restoreFile (PgTester/dataSource) "/nonexistent/dump.sql"))))
  (testing "a failing statement is named"
    (is (thrown-with-msg? java.sql.SQLException #"in: select nope"
                          (PgTester/restore (PgTester/dataSource) "select nope;\n")))))
