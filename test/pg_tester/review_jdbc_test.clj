(ns pg-tester.review-jdbc-test
  "jdbc getter conversions, parameter binding and restore filtering, compared to pgjdbc"
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [pg-tester.harness :as h])
  (:import [io.github.sirmspencer.phogres Phogres]
           [java.sql Connection ResultSet SQLException]
           [java.time LocalDate LocalDateTime]
           [org.postgresql.util PGInterval]))

(defn- describe-value
  [v]
  (cond
    (nil? v) nil
    ;; NaN never equals itself
    (and (float? v) (Double/isNaN (double v))) [(.getSimpleName (class v)) "NaN"]
    ;; date and timestamp equality ignores nothing visible, so compare their text
    (instance? java.util.Date v) [(.getSimpleName (class v)) (str v)]
    :else [(.getSimpleName (class v)) v]))

(defn- read-first
  "a function of a connection that runs sql and reads the first row with getter"
  [sql getter]
  (fn [^Connection con]
    (try
      (with-open [st (.createStatement con)
                  rs (.executeQuery st sql)]
        (.next rs)
        (describe-value (getter rs)))
      (catch SQLException e {:error (.getSQLState e)})
      (catch Exception e {:exception (.getSimpleName (class e))}))))

(defn- same-reads
  "asserts each [sql getter-name getter] reads the same from postgres and pg-tester"
  [cases]
  (doseq [[sql getter-name getter] cases]
    (testing (str getter-name " of " sql)
      (h/same (read-first sql getter)))))

(deftest get-boolean-converts-like-pgjdbc
  (same-reads
   (for [expr ["0" "1" "2" "0.0::numeric" "1.0::numeric" "'f'" "'false'" "'0'" "'1'" "' TRUE '"
               "'yes'" "'no'" "'on'" "'off'" "'y'" "'n'" "'maybe'" "true" "false" "null::text"
               "1.5::float8"]]
     [(str "select " expr " as active") "getBoolean" #(.getBoolean ^ResultSet % "active")])))

(deftest numeric-getters-convert-like-pgjdbc
  (same-reads
   (for [expr ["'42'" "' 42 '" "'42.7'" "'abc'" "'1e3'" "42.7::numeric" "3000000000::int8"
               "'NaN'::float8" "true" "null::int" "'2.5'" "70000" "300" "-129" "1e40::float8"]
         [getter-name getter] [["getInt" #(.getInt ^ResultSet % 1)]
                               ["getLong" #(.getLong ^ResultSet % 1)]
                               ["getDouble" #(.getDouble ^ResultSet % 1)]
                               ["getShort" #(.getShort ^ResultSet % 1)]
                               ["getByte" #(.getByte ^ResultSet % 1)]
                               ["getFloat" #(.getFloat ^ResultSet % 1)]]]
     [(str "select " expr " as n") getter-name getter])))

(deftest date-getters-convert-like-pgjdbc
  (testing "unparseable text fails getDate; pgjdbc throws ArrayIndexOutOfBoundsException, so this is pg-tester only"
    (doseq [expr ["'abc'" "42"]]
      (is (= {:error "22007"}
             (h/with-fake (second (first h/impls))
               (read-first (str "select " expr " as d") #(.getDate ^ResultSet % 1)))))))
  (same-reads
   (for [expr ["'2024-01-02 03:04:05'::timestamp" "'2024-01-02 03:04:05+00'::timestamptz"
               "'2024-01-02'::date" "'2024-01-02 03:04:05'" "'2024-01-02'" "'abc'" "42" "null::date"]
         [getter-name getter] [["getDate" #(.getDate ^ResultSet % 1)]
                               ["getTimestamp" #(.getTimestamp ^ResultSet % 1)]
                               ["getObject LocalDate" #(.getObject ^ResultSet % 1 LocalDate)]
                               ["getObject LocalDateTime" #(.getObject ^ResultSet % 1 LocalDateTime)]]
         :when (not (and (= getter-name "getDate") (#{"'abc'" "42"} expr)))]
     [(str "select " expr " as d") getter-name getter])))

(deftest get-string-uses-the-column-type
  (same-reads
   (for [expr ["true" "false" "'2024-01-02 03:04:05+00'::timestamptz" "'2024-01-02 03:04:05'::timestamp"
               "array[true, false]"]]
     [(str "select " expr " as v") "getString" #(.getString ^ResultSet % 1)])))

(defn- bind-interval
  [sql ^PGInterval interval]
  (fn [^Connection con]
    (with-open [ps (.prepareStatement con sql)]
      (.setObject ps 1 interval)
      (with-open [rs (.executeQuery ps)]
        (.next rs)
        (.getString rs 1)))))

(deftest interval-parameters
  (testing "a null PGInterval binds null"
    (is (= "t" (h/same (bind-interval "select (?::interval) is null" (doto (PGInterval.) (.setValue nil)))))))
  (testing "tiny seconds survive binding"
    (h/same (bind-interval "select ?::interval::text" (PGInterval. 0 0 0 0 0 0.0001)))))

(deftest restore-keeps-data-mentioning-owner-to
  (with-open [con (jdbc/get-connection (Phogres/dataSource))]
    (Phogres/restore con (str "CREATE TABLE public.notes (id integer, body text);\n"
                              "ALTER TABLE public.notes OWNER TO postgres;\n"
                              "ALTER SCHEMA public OWNER TO pg_database_owner;\n"
                              "INSERT INTO public.notes VALUES (1, 'reassign owner to bob');\n"))
    (is (= [{:notes/id 1 :notes/body "reassign owner to bob"}]
           (jdbc/execute! con ["select * from public.notes"])))))
