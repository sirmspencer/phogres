(ns pg-tester.core-test
  "pg-tester behavior that does not need a comparison against postgres"
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.result-set :as rs]
            [pg-tester.core :as pg])
  (:import [pgtester PgTester]))

(def impls
  [{:name "clojure" :datasource pg/datasource :prefix "jdbc:pg-tester"
    :reset pg/reset-db! :drop-db pg/drop-db!}
   {:name "java" :datasource #(PgTester/dataSource) :prefix PgTester/URL_PREFIX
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
