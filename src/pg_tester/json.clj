(ns pg-tester.json
  "json and jsonb values. a value holds parsed data: maps, vectors, strings,
  BigDecimal numbers, booleans and ::null for json null, which differs from sql null.
  json keeps its input text, as postgres does"
  (:require [pg-tester.error :as err])
  (:import [java.math BigDecimal]))

(defrecord Json [kind data text])

(defn json?
  [v]
  (instance? Json v))

(defn- invalid
  [kind s]
  (err/throw! "22P02" "invalid input syntax for type %s" (name kind) s))

;; parsing

(defn- parse-data
  [^String s kind]
  (let [n (count s)
        pos (int-array [0])
        fail #(invalid kind s)
        peek-char (fn [] (when (< (aget pos 0) n) (.charAt s (aget pos 0))))
        advance (fn [] (aset pos 0 (inc (aget pos 0))))
        skip-ws (fn [] (while (let [c (peek-char)] (and c (Character/isWhitespace (char c)))) (advance)))
        expect (fn [c] (if (= c (peek-char)) (advance) (fail)))
        literal (fn [word v]
                  (if (.startsWith s ^String word (aget pos 0))
                    (do (aset pos 0 (+ (aget pos 0) (count word))) v)
                    (fail)))
        parse-string (fn []
                       (expect \")
                       (let [sb (StringBuilder.)]
                         (loop []
                           (let [c (or (peek-char) (fail))]
                             (advance)
                             (cond
                               (= c \") (str sb)
                               (= c \\) (let [e (or (peek-char) (fail))]
                                          (advance)
                                          (case e
                                            \" (.append sb \")
                                            \\ (.append sb \\)
                                            \/ (.append sb \/)
                                            \b (.append sb \backspace)
                                            \f (.append sb \formfeed)
                                            \n (.append sb \newline)
                                            \r (.append sb \return)
                                            \t (.append sb \tab)
                                            \u (let [start (aget pos 0)]
                                                 (when (> (+ start 4) n) (fail))
                                                 (.append sb (char (Integer/parseInt (subs s start (+ start 4)) 16)))
                                                 (aset pos 0 (+ start 4)))
                                            (fail))
                                          (recur))
                               (< (int c) 32) (fail)
                               :else (do (.append sb c) (recur)))))))
        parse-number (fn []
                       (let [start (aget pos 0)]
                         (while (some-> (peek-char) (#(or (Character/isDigit (char %)) (#{\- \+ \. \e \E} %)))) (advance))
                         (let [t (subs s start (aget pos 0))]
                           (if (re-matches #"-?(0|[1-9]\d*)(\.\d+)?([eE][+-]?\d+)?" t)
                             (BigDecimal. t)
                             (fail)))))]
    (letfn [(value []
              (skip-ws)
              (let [c (peek-char)]
                (cond
                  (= c \{) (do (advance) (skip-ws)
                               (if (= \} (peek-char))
                                 (do (advance) {})
                                 (loop [m {}]
                                   (skip-ws)
                                   (let [k (parse-string)]
                                     (skip-ws) (expect \:)
                                     ;; duplicate keys keep the last value, as jsonb does
                                     (let [m (assoc m k (value))]
                                       (skip-ws)
                                       (case (peek-char)
                                         \, (do (advance) (recur m))
                                         \} (do (advance) m)
                                         (fail)))))))
                  (= c \[) (do (advance) (skip-ws)
                               (if (= \] (peek-char))
                                 (do (advance) [])
                                 (loop [v []]
                                   (let [v (conj v (value))]
                                     (skip-ws)
                                     (case (peek-char)
                                       \, (do (advance) (recur v))
                                       \] (do (advance) v)
                                       (fail))))))
                  (= c \") (parse-string)
                  (= c \t) (literal "true" true)
                  (= c \f) (literal "false" false)
                  (= c \n) (literal "null" ::null)
                  (some? c) (parse-number)
                  :else (fail))))]
      (let [v (value)]
        (skip-ws)
        (when (< (aget pos 0) n) (fail))
        v))))

;; writing

(defn- key-order
  "jsonb orders object keys by length, then bytewise"
  [^String a ^String b]
  (let [ab (.getBytes a "UTF-8")
        bb (.getBytes b "UTF-8")]
    (if (not= (alength ab) (alength bb))
      (compare (alength ab) (alength bb))
      (java.util.Arrays/compareUnsigned ab bb))))

(defn- write-string
  [^StringBuilder sb ^String s]
  (.append sb \")
  (doseq [c s]
    (case c
      \" (.append sb "\\\"")
      \\ (.append sb "\\\\")
      \backspace (.append sb "\\b")
      \formfeed (.append sb "\\f")
      \newline (.append sb "\\n")
      \return (.append sb "\\r")
      \tab (.append sb "\\t")
      (if (< (int c) 32)
        (.append sb (format "\\u%04x" (int c)))
        (.append sb c))))
  (.append sb \"))

(defn- write-data
  [^StringBuilder sb v]
  (cond
    (map? v) (if (empty? v)
               (.append sb "{}")
               (do (.append sb \{)
                   (doseq [[i k] (map-indexed vector (sort key-order (keys v)))]
                     (when (pos? i) (.append sb ", "))
                     (write-string sb k)
                     (.append sb ": ")
                     (write-data sb (get v k)))
                   (.append sb \})))
    (vector? v) (do (.append sb \[)
                    (doseq [[i x] (map-indexed vector v)]
                      (when (pos? i) (.append sb ", "))
                      (write-data sb x))
                    (.append sb \]))
    (string? v) (write-string sb v)
    (= ::null v) (.append sb "null")
    (boolean? v) (.append sb (str v))
    (instance? BigDecimal v) (.append sb (.toPlainString ^BigDecimal v))
    (number? v) (.append sb (.toPlainString (bigdec v)))
    :else (err/throw! "22023" "cannot convert %s to json" (.getName (class v)))))

(defn data->text
  [v]
  (let [sb (StringBuilder.)]
    (write-data sb v)
    (str sb)))

;; values

(defn from-data
  "a jsonb value holding data"
  [data]
  (->Json :jsonb data nil))

(defn parse
  [kind ^String s]
  (let [data (parse-data s kind)]
    (->Json kind data (when (= kind :json) s))))

(defn text
  [^Json v]
  (or (:text v) (data->text (:data v))))

(defn convert
  "json <-> jsonb"
  [^Json v kind]
  (cond
    (= kind (:kind v)) v
    (= kind :jsonb) (->Json :jsonb (:data v) nil)
    :else (->Json :json (:data v) (text v))))

(defn normalize
  "data with numbers normalized, so values equal under jsonb = compare equal"
  [v]
  (cond
    (map? v) (update-vals v normalize)
    (vector? v) (mapv normalize v)
    (instance? BigDecimal v) (let [s (.stripTrailingZeros ^BigDecimal v)]
                               (if (neg? (.scale s)) (.setScale s 0) s))
    :else v))

(defn- contains-data?
  [a b top]
  (cond
    (and (map? a) (map? b)) (every? (fn [[k bv]] (and (contains? a k) (contains-data? (get a k) bv false))) b)
    (and (vector? a) (vector? b)) (every? (fn [bv] (some #(contains-data? % bv false) a)) b)
    ;; a top level array contains a scalar it holds
    (and top (vector? a) (not (coll? b))) (boolean (some #(= (normalize %) (normalize b)) a))
    (or (coll? a) (coll? b)) false
    :else (= (normalize a) (normalize b))))

(defn contains-json?
  [^Json a ^Json b]
  (contains-data? (:data a) (:data b) true))

(defn- wrap
  [data]
  (when (and (some? data) (not= data ::absent))
    (from-data data)))

(defn- skip-ws
  [^String s i]
  (loop [i i] (if (and (< i (count s)) (Character/isWhitespace (.charAt s i))) (recur (inc i)) i)))

(defn- value-end
  "index just past the json value starting at i"
  [^String s i]
  (let [n (count s)
        string-end (fn [i] (loop [j (inc i)]
                             (case (.charAt s j)
                               \\ (recur (+ j 2))
                               \" (inc j)
                               (recur (inc j)))))]
    (case (.charAt s i)
      \" (string-end i)
      (\{ \[) (loop [j (inc i) depth 1]
                (if (zero? depth)
                  j
                  (case (.charAt s j)
                    \" (recur (string-end j) depth)
                    (\{ \[) (recur (inc j) (inc depth))
                    (\} \]) (recur (inc j) (dec depth))
                    (recur (inc j) depth))))
      (loop [j i]
        (if (and (< j n) (not (#{\, \} \]} (.charAt s j))) (not (Character/isWhitespace (.charAt s j))))
          (recur (inc j))
          j)))))

(defn- member-text
  "the original text of an object member or array element of json text, nil when absent"
  [^String s k]
  (let [start (skip-ws s 0)
        open (.charAt s start)]
    (loop [i (skip-ws s (inc start)) idx 0 found nil]
      (if (or (>= i (count s)) (#{\} \]} (.charAt s i)))
        found
        (if (= open \{)
          (let [key-end (value-end s i)
                key (parse-data (subs s i key-end) :json)
                vstart (skip-ws s (inc (skip-ws s key-end)))
                vend (value-end s vstart)
                found (if (= key k) (subs s vstart vend) found)]
            (recur (skip-ws s (let [j (skip-ws s vend)] (if (= \, (.charAt s j)) (inc j) j))) (inc idx) found))
          (let [vend (value-end s i)
                found (if (= idx k) (subs s i vend) found)]
            (recur (skip-ws s (let [j (skip-ws s vend)] (if (= \, (.charAt s j)) (inc j) j))) (inc idx) found)))))))

(declare field*)

(defn field
  "a -> k: object field by text key, array element by integer index.
  json keeps the member's original text"
  [^Json v k]
  (let [r (field* v k)]
    (if (and r (= :json (:kind v)))
      (let [data (:data v)
            k (if (and (vector? data) (integer? k) (neg? (long k))) (+ (count data) (long k)) k)
            t (member-text (:text v) k)]
        (->Json :json (:data r) t))
      r)))

(defn- field*
  [^Json v k]
  (let [data (:data v)]
    (wrap (cond
            (and (map? data) (string? k)) (get data k ::absent)
            (and (vector? data) (integer? k)) (let [i (long k)
                                                    i (if (neg? i) (+ (count data) i) i)]
                                                (if (< -1 i (count data)) (nth data i) ::absent))
            ;; a scalar reads as a one element array
            (and (not (coll? data)) (integer? k) (#{0 -1} (long k))) data
            :else ::absent))))

(defn path
  "v #> '{a,0,b}'"
  [^Json v steps]
  (reduce (fn [acc step]
            (if (nil? acc)
              (reduced nil)
              (let [data (:data acc)]
                (field acc (if (and (vector? data) (re-matches #"-?\d+" step)) (parse-long step) step)))))
          v
          steps))

(defn as-text
  "the ->> form: strings unquoted, json null as sql null"
  [^Json v]
  (when v
    (let [data (:data v)]
      (cond
        (= ::null data) nil
        (string? data) data
        :else (data->text data)))))

(defn type-of
  [^Json v]
  (let [data (:data v)]
    (cond
      (map? data) "object"
      (vector? data) "array"
      (string? data) "string"
      (boolean? data) "boolean"
      (= ::null data) "null"
      :else "number")))

(defn concat-json
  "a || b: objects merge, anything else concatenates as arrays"
  [^Json a ^Json b]
  (let [x (:data a) y (:data b)
        as-vec #(if (vector? %) % [%])]
    (from-data (if (and (map? x) (map? y)) (merge x y) (into (as-vec x) (as-vec y))))))

(defn remove-key
  "a - 'k': drops an object key, or matching strings from an array"
  [^Json a k]
  (let [x (:data a)]
    (cond
      (map? x) (from-data (dissoc x k))
      (vector? x) (from-data (filterv #(not= k %) x))
      :else (err/throw! "22023" "cannot delete from scalar"))))

(defn json-value
  "a json value with the given text"
  [^String s]
  (parse :json s))

(defn has-key?
  "jsonb ? k: an object key, a string array element, or an equal string scalar"
  [^Json v k]
  (let [data (:data v)]
    (boolean (cond
               (map? data) (contains? data k)
               (vector? data) (some #(= k %) data)
               :else (= k data)))))

(defn remove-index
  "a - i: drops an array element, counting from the end when negative"
  [^Json a i]
  (let [x (:data a)]
    (cond
      (vector? x) (let [n (count x)
                        i (if (neg? i) (+ n i) i)]
                    (if (< -1 i n) (from-data (into (subvec x 0 i) (subvec x (inc i)))) a))
      (map? x) (err/throw! "22023" "cannot delete from object using integer index")
      :else (err/throw! "22023" "cannot delete from scalar"))))

(defn- array-index
  "position for a path step into an array of n elements, nil when out of range"
  [^String step n]
  (let [i (or (parse-long step) (err/throw! "22P02" "path element is not an integer: %s" step))]
    (if (neg? i) (+ n i) i)))

(defn- update-path
  "applies f to the data at path. f gets the parent container and the final step"
  [data steps f]
  (if (= 1 (count steps))
    (f data (first steps))
    (let [step (first steps)]
      (cond
        (map? data) (if (contains? data step)
                      (assoc data step (update-path (get data step) (rest steps) f))
                      data)
        (vector? data) (let [i (array-index step (count data))]
                         (if (< -1 i (count data))
                           (assoc data i (update-path (nth data i) (rest steps) f))
                           data))
        :else data))))

(defn delete-path
  "a #- path"
  [^Json a steps]
  (when-not (coll? (:data a))
    (err/throw! "22023" "cannot delete path in scalar"))
  (if (empty? steps)
    a
    (from-data (update-path (:data a) steps
                            (fn [c step]
                              (cond
                                (map? c) (dissoc c step)
                                (vector? c) (let [i (array-index step (count c))]
                                              (if (< -1 i (count c)) (into (subvec c 0 i) (subvec c (inc i))) c))
                                :else c))))))

(defn set-path
  "jsonb_set"
  [^Json a steps ^Json new create]
  (when-not (coll? (:data a))
    (err/throw! "22023" "cannot set path in scalar"))
  (if (empty? steps)
    a
    (from-data (update-path (:data a) steps
                            (fn [c step]
                              (cond
                                (map? c) (if (or create (contains? c step)) (assoc c step (:data new)) c)
                                (vector? c) (let [n (count c)
                                                  i (array-index step n)]
                                              (cond
                                                (< -1 i n) (assoc c i (:data new))
                                                (not create) c
                                                (neg? i) (into [(:data new)] c)
                                                :else (conj c (:data new))))
                                :else c))))))

(defn insert-path
  "jsonb_insert: adds a value before (or after) an array position, or a new object key"
  [^Json a steps ^Json new after]
  (when-not (coll? (:data a))
    (err/throw! "22023" "cannot set path in scalar"))
  (from-data (update-path (:data a) steps
                          (fn [c step]
                            (cond
                              (map? c) (if (contains? c step)
                                         (err/throw! "22023" "cannot replace existing key")
                                         (assoc c step (:data new)))
                              (vector? c) (let [n (count c)
                                                i (array-index step n)
                                                i (if after (inc i) i)
                                                i (max 0 (min n i))]
                                            (into (conj (subvec c 0 i) (:data new)) (subvec c i)))
                              :else c)))))

(defn strip-nulls
  "drops object fields holding json null, at every depth"
  [^Json v]
  (letfn [(strip [x]
            (cond
              (map? x) (into {} (keep (fn [[k y]] (when-not (= ::null y) [k (strip y)]))) x)
              (vector? x) (mapv strip x)
              :else x))]
    (let [data (strip (:data v))]
      (if (= :json (:kind v)) (->Json :json data (data->text data)) (from-data data)))))

(defn pretty
  "jsonb_pretty: four space indents"
  [^Json v]
  (let [sb (StringBuilder.)
        indent #(.append sb (apply str (repeat (* 4 %) \space)))]
    (letfn [(write [x depth]
              (cond
                (and (map? x) (seq x))
                (do (.append sb "{\n")
                    (doseq [[i k] (map-indexed vector (sort key-order (keys x)))]
                      (when (pos? i) (.append sb ",\n"))
                      (indent (inc depth))
                      (write-string sb k)
                      (.append sb ": ")
                      (write (get x k) (inc depth)))
                    (.append sb "\n")
                    (indent depth)
                    (.append sb "}"))
                (and (vector? x) (seq x))
                (do (.append sb "[\n")
                    (doseq [[i y] (map-indexed vector x)]
                      (when (pos? i) (.append sb ",\n"))
                      (indent (inc depth))
                      (write y (inc depth)))
                    (.append sb "\n")
                    (indent depth)
                    (.append sb "]"))
                :else (write-data sb x)))]
      (write (:data v) 0)
      (str sb))))

(defn ->data
  "converts a sql value into json data"
  [v]
  (cond
    (nil? v) ::null
    (json? v) (:data v)
    (string? v) v
    (boolean? v) v
    (instance? BigDecimal v) v
    (or (instance? Integer v) (instance? Long v) (instance? Short v)) (BigDecimal/valueOf (long v))
    (or (instance? Double v) (instance? Float v)) (BigDecimal. (str v))
    (vector? v) (mapv ->data v)
    :else (str v)))
