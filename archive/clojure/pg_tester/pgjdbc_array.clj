(ns pg-tester.pgjdbc-array
  "pg-tester arrays as org.postgresql.jdbc.PgArray instances, so code written for
  pgjdbc's class (next.jdbc ReadableColumn extensions, instance? checks) sees one.
  loaded only when pgjdbc is on the classpath; every method reads the pg-tester
  array and pgjdbc's own decoding never runs"
  (:import [java.sql Array]
           [org.postgresql.core BaseConnection TypeInfo]
           [org.postgresql.jdbc PgArray]))

(def ^:private connection
  "PgArray's constructor only asks the connection for the array delimiter"
  (reify BaseConnection
    (getTypeInfo [_]
      (reify TypeInfo
        (getArrayDelimiter [_ _] \,)))))

(defn wrap
  "array as a PgArray"
  ^PgArray [^Array array]
  (proxy [PgArray] [connection (int 0) "{}"]
    (getArray
      ([] (.getArray array))
      ([m] (.getArray array ^java.util.Map m))
      ([index n] (.getArray array (long index) (int n)))
      ([index n m] (.getArray array (long index) (int n) ^java.util.Map m)))
    (getArrayImpl
      ([m] (.getArray array ^java.util.Map m))
      ([index n m] (.getArray array (long index) (int n) ^java.util.Map m)))
    (getBaseType [] (.getBaseType array))
    (getBaseTypeName [] (.getBaseTypeName array))
    (getResultSet
      ([] (.getResultSet array))
      ([m] (.getResultSet array ^java.util.Map m))
      ([index n] (.getResultSet array (long index) (int n)))
      ([index n m] (.getResultSet array (long index) (int n) ^java.util.Map m)))
    (getResultSetImpl
      ([m] (.getResultSet array ^java.util.Map m))
      ([index n m] (.getResultSet array (long index) (int n) ^java.util.Map m)))
    (isBinary [] false)
    (toBytes [] nil)
    (toString [] (str array))
    (free [] (.free array))))
