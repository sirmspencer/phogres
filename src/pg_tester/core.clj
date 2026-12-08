(ns pg-tester.core
  "public api: in-memory postgres-like databases exposed as javax.sql.DataSource
  and as jdbc:pg-tester:<name> urls"
  (:require [clojure.string :as str]
            [pg-tester.engine :as engine]
            [pg-tester.jdbc :as jdbc])
  (:import [java.sql Driver DriverManager DriverPropertyInfo SQLFeatureNotSupportedException]))

(defn create-db
  "a fresh, empty in-memory database"
  ([] (create-db "pg_tester"))
  ([db-name]
   {:name db-name
    :state (atom (engine/empty-db))
    :lock (Object.)}))

(defn datasource
  "a javax.sql.DataSource for db, or for a fresh database when called with no args"
  ([] (datasource (create-db)))
  ([db] (jdbc/datasource db)))

;; named databases, shared by every url that names them

(defonce ^:private registry (atom {}))

(defn named-db
  "the database registered under db-name, created on first use"
  [db-name]
  (or (get @registry db-name)
      (get (swap! registry #(cond-> % (not (contains? % db-name)) (assoc db-name (create-db db-name))))
           db-name)))

(defn reset-db!
  "empties a named database, keeping its registration"
  [db-name]
  (when-let [db (get @registry db-name)]
    (locking (:lock db)
      (reset! (:state db) (engine/empty-db))))
  nil)

(defn drop-db!
  "forgets a named database; the next url naming it starts empty"
  [db-name]
  (swap! registry dissoc db-name)
  nil)

(def url-prefix "jdbc:pg-tester")

(defn- url-db
  "jdbc:pg-tester:<name>[?...] names a shared database; jdbc:pg-tester: alone is a fresh one"
  [^String url]
  (when (and url (or (= url url-prefix) (str/starts-with? url (str url-prefix ":"))))
    (let [db-name (-> (subs url (count url-prefix))
                      (str/replace #"^:" "")
                      (str/replace #"\?.*$" ""))]
      (if (str/blank? db-name) (create-db) (named-db db-name)))))

(defonce ^:private driver
  (let [d (reify Driver
            (connect [_ url _] (some-> (url-db url) jdbc/connection))
            (acceptsURL [_ url] (boolean (and url (or (= url url-prefix) (str/starts-with? url (str url-prefix ":"))))))
            (getPropertyInfo [_ _ _] (make-array DriverPropertyInfo 0))
            (getMajorVersion [_] 0)
            (getMinorVersion [_] 1)
            (jdbcCompliant [_] false)
            (getParentLogger [_] (throw (SQLFeatureNotSupportedException.))))]
    (DriverManager/registerDriver d)
    d))
