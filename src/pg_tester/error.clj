(ns pg-tester.error
  "sql exceptions carrying postgres sqlstate codes"
  (:import [java.sql SQLException]))

(defn throw!
  [^String state fmt & args]
  (throw (SQLException. (str "ERROR: " (apply format fmt args)) state)))

(defn unsupported
  [fmt & args]
  (throw (SQLException. (str "ERROR: pg-tester does not support " (apply format fmt args)) "0A000")))
