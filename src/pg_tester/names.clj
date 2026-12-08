(ns pg-tester.names
  "schema qualified names. tables, views, sequences, indexes and types are keyed
  by \"schema.name\"; names written without a schema resolve against the
  session's search_path."
  (:require [clojure.string :as str]
            [pg-tester.error :as err]))

(def default-path
  "postgres's default search_path"
  ["$user" "public"])

(def ^:dynamic *search-path*
  "the search_path of the statement being executed"
  default-path)

(defn session-path
  "the search_path a session is using: SET LOCAL wins over SET"
  [session]
  (if-let [s (some-> session deref)]
    (or (:local-path s) (:path s) default-path)
    default-path))

(defn qualified?
  [n]
  (and (string? n) (str/includes? n ".")))

(defn qualify
  [schema n]
  (str schema "." n))

(defn schema-of
  [k]
  (when-let [i (some-> k (str/index-of "."))]
    (subs k 0 i)))

(defn bare
  "the object name of a possibly qualified name"
  [k]
  (if-let [i (some-> k (str/index-of "."))]
    (subs k (inc i))
    k))

(defn path-schemas
  "the schemas on the search path that exist, in order. $user names the postgres role"
  [db]
  (let [schemas (:schemas db)]
    (distinct (filter #(contains? schemas %) (replace {"$user" "postgres"} *search-path*)))))

(defn lookup
  "the key of the first object named n in any of the given db maps, searching the
  path when n has no schema; nil when there is none"
  [db kinds n]
  (when n
    (let [found? (fn [k] (some #(get-in db [% k]) kinds))]
      (if (qualified? n)
        (when (found? n) n)
        (some #(let [k (qualify % n)] (when (found? k) k)) (path-schemas db))))))

(defn resolve-name
  "n resolved against kinds, or n unchanged so the caller reports it missing"
  [db kinds n]
  (or (lookup db kinds n) n))

(defn check-schema
  [db s]
  (when-not (contains? (:schemas db) s)
    (err/throw! "3F000" "schema \"%s\" does not exist" s))
  s)

(defn creation-name
  "the key a new object named n gets: its own schema, or the first one on the path"
  [db n]
  (if (qualified? n)
    (do (check-schema db (schema-of n)) n)
    (qualify (or (first (path-schemas db))
                 (err/throw! "3F000" "no schema has been selected to create in"))
             n)))

(defn display
  "a key as postgres prints it: bare when its schema is on the search path"
  [k]
  (if (and (qualified? k) (some #{(schema-of k)} (replace {"$user" "postgres"} *search-path*)))
    (bare k)
    k))

(defn quote-ident
  "an identifier as postgres prints it, quoted unless it is a plain lower case name"
  [s]
  (if (re-matches #"[a-z_][a-z0-9_$]*" s)
    s
    (str "\"" (str/replace s "\"" "\"\"") "\"")))

(defn path-text
  "search_path as SHOW prints it"
  [path]
  (str/join ", " (map quote-ident path)))
