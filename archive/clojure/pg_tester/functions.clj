(ns pg-tester.functions
  "scalar functions: string, math and date/time"
  (:require [clojure.string :as str]
            [pg-tester.error :as err]
            [pg-tester.interval :as interval]
            [pg-tester.names :as names]
            [pg-tester.textsearch :as tsearch]
            [pg-tester.types :as types])
  (:import [java.math BigDecimal MathContext RoundingMode]
           [java.sql Timestamp]
           [java.time DayOfWeek Instant LocalDate LocalDateTime ZoneId ZoneOffset]
           [java.time.format TextStyle]
           [java.time.temporal ChronoUnit IsoFields]
           [java.util Locale]
           [java.util.regex Matcher Pattern]))

;; helpers

(defn- no-function
  [fname xs]
  (err/throw! "42883" "function %s(%s) does not exist" fname
              (str/join ", " (map #(if (#{:unknown :dynamic} (:type %)) "unknown" (types/type-name (:type %))) xs))))

(defn- arity
  [fname xs & counts]
  (when-not (some #{(count xs)} counts)
    (no-function fname xs)))

(defn- strict
  "applies f to the evaluated arguments, null when any is null"
  [xs t f]
  (let [fs (mapv :f xs)]
    {:type t
     :f (case (count fs)
          0 (fn [_ _] (f))
          1 (let [[a] fs] (fn [r c] (when-some [x (a r c)] (f x))))
          2 (let [[a b] fs] (fn [r c] (when-some [x (a r c)] (when-some [y (b r c)] (f x y)))))
          3 (let [[a b d] fs] (fn [r c] (when-some [x (a r c)] (when-some [y (b r c)] (when-some [z (d r c)] (f x y z))))))
          (fn [r c] (let [vs (mapv #(% r c) fs)] (when-not (some nil? vs) (apply f vs)))))}))

(defn- lenient
  "applies f to the evaluated arguments, nulls included"
  [xs t f]
  (let [fs (mapv :f xs)]
    {:type t :f (fn [r c] (apply f (map #(% r c) fs)))}))

(defn- int-type?
  [t]
  (#{:int2 :int4 :int8} t))

(defn- numeric-or-float
  "postgres picks the numeric variant for numeric input and double precision otherwise"
  [t]
  (if (= t :numeric) :numeric :float8))

(defn- bd
  ^BigDecimal [v]
  (cond
    (instance? BigDecimal v) v
    (or (instance? Double v) (instance? Float v)) (BigDecimal/valueOf (double v))
    :else (BigDecimal/valueOf (long v))))

(defn- int-of
  [t v]
  (case t
    :int8 (long v)
    :int2 (int v)
    (int v)))

(def ^:private mc (MathContext. 34))

(defn- numeric-scale
  "scale postgres gives transcendental numeric results"
  ^BigDecimal [^BigDecimal v & inputs]
  (.setScale v (int (apply max 16 (map #(.scale ^BigDecimal %) inputs))) RoundingMode/HALF_UP))

(defn- text
  "postgres text output of a value of type t"
  [v t]
  (cond
    (nil? v) nil
    (and (instance? Timestamp v) (= t :timestamptz)) (types/timestamptz-text v)
    (boolean? v) (if v "t" "f")
    :else (types/text-form v)))

;; strings

(defn- code-points
  ^long [^String s]
  (.codePointCount s 0 (count s)))

(defn- cp-sub
  "substring by code point positions, 0-based start, clamped"
  [^String s start end]
  (let [n (code-points s)
        start (max 0 (min n start))
        end (max start (min n end))]
    (subs s (.offsetByCodePoints s 0 (int start)) (.offsetByCodePoints s 0 (int end)))))

(defn- substring
  [^String s from len]
  (let [from (long from)]
    (when (and len (neg? (long len)))
      (err/throw! "22011" "negative substring length not allowed"))
    (cp-sub s (dec from) (if len (+ (dec from) (long len)) Long/MAX_VALUE))))

(defn- trim-chars
  [^String s ^String chars mode]
  (let [drop? #(str/index-of chars (str %))
        start (if (#{:both :leading} mode)
                (or (first (keep-indexed (fn [i c] (when-not (drop? c) i)) s)) (count s))
                0)
        end (if (#{:both :trailing} mode)
              (inc (or (last (keep-indexed (fn [i c] (when-not (drop? c) i)) s)) (dec start)))
              (count s))]
    (if (< end start) "" (subs s start end))))

(defn- initcap
  [^String s]
  (let [sb (StringBuilder.)]
    (reduce (fn [prev-alnum c]
              (.append sb (if prev-alnum (Character/toLowerCase (char c)) (Character/toUpperCase (char c))))
              (Character/isLetterOrDigit (char c)))
            false
            s)
    (str sb)))

(defn- pad
  [^String s n ^String fill left?]
  (let [n (long n)
        len (code-points s)]
    (cond
      (<= n 0) ""
      (>= len n) (cp-sub s 0 n)
      (empty? fill) s
      :else (let [padding (apply str (take (- n len) (cycle fill)))]
              (if left? (str padding s) (str s padding))))))

(defn- split-part
  [^String s ^String delim n]
  (let [n (long n)]
    (when (zero? n)
      (err/throw! "22023" "field position must not be zero"))
    (let [parts (if (empty? delim) [s] (str/split s (re-pattern (Pattern/quote delim)) -1))
          i (if (pos? n) (dec n) (+ (count parts) n))]
      (if (< -1 i (count parts)) (nth parts i) ""))))

(defn- regex
  "compiles a postgres regular expression with optional flags"
  ^Pattern [^String pat flags]
  (let [flags (or flags "")]
    (try
      (Pattern/compile pat (cond-> 0 (str/includes? flags "i") (bit-or Pattern/CASE_INSENSITIVE Pattern/UNICODE_CASE)))
      (catch java.util.regex.PatternSyntaxException e
        (err/throw! "2201B" "invalid regular expression: %s" (.getDescription e))))))

(defn- regex-replacement
  "postgres replacement text (\\1, &) as java replacement text"
  [^String rep]
  (let [sb (StringBuilder.)]
    (loop [i 0]
      (when (< i (count rep))
        (let [c (.charAt rep i)]
          (cond
            (and (= c \\) (< (inc i) (count rep)))
            (let [d (.charAt rep (inc i))]
              (cond
                (Character/isDigit d) (.append sb (str "$" d))
                (= d \&) (.append sb "&")
                :else (.append sb (Matcher/quoteReplacement (str d))))
              (recur (+ i 2)))
            (= c \&) (do (.append sb "$0") (recur (inc i)))
            :else (do (.append sb (Matcher/quoteReplacement (str c))) (recur (inc i)))))))
    (str sb)))

(defn- regexp-replace
  [^String s pat rep & [flags]]
  (let [m (.matcher (regex pat flags) s)
        r (regex-replacement rep)]
    (if (str/includes? (or flags "") "g") (.replaceAll m r) (.replaceFirst m r))))

(defn- regexp-match
  [^String s pat & [flags]]
  (let [m (.matcher (regex pat flags) s)]
    (when (.find m)
      (if (zero? (.groupCount m))
        [(.group m)]
        (mapv #(.group m (int %)) (range 1 (inc (.groupCount m))))))))

(defn- regex-substring
  "substring(s from pattern): the first group, or the whole match"
  [^String s pat]
  (let [m (.matcher (regex pat nil) s)]
    (when (.find m)
      (if (pos? (.groupCount m)) (.group m 1) (.group m)))))

(defn similar-pattern
  "SQL SIMILAR TO pattern as a java regex"
  [^String pat ^String esc]
  (let [esc (when (seq esc) (first esc))
        sb (StringBuilder.)]
    (loop [i 0]
      (when (< i (count pat))
        (let [c (.charAt pat i)]
          (cond
            (and esc (= c esc) (< (inc i) (count pat))) (do (.append sb (Pattern/quote (str (.charAt pat (inc i))))) (recur (+ i 2)))
            (= c \%) (do (.append sb ".*") (recur (inc i)))
            (= c \_) (do (.append sb ".") (recur (inc i)))
            (= c \.) (do (.append sb "\\.") (recur (inc i)))
            (= c \\) (do (.append sb "\\\\") (recur (inc i)))
            :else (do (.append sb c) (recur (inc i)))))))
    (Pattern/compile (str sb) Pattern/DOTALL)))

(defn- quote-ident
  [^String s]
  (if (re-matches #"[a-z_][a-z0-9_$]*" s) s (str "\"" (str/replace s "\"" "\"\"") "\"")))

(defn- quote-literal
  [^String s]
  (if (str/includes? s "\\")
    (str "E'" (-> s (str/replace "\\" "\\\\") (str/replace "'" "''")) "'")
    (str "'" (str/replace s "'" "''") "'")))

(defn- format-text
  [^String fmt args]
  (let [sb (StringBuilder.)]
    (loop [i 0 [a & more :as args] args]
      (if (>= i (count fmt))
        (str sb)
        (let [c (.charAt fmt i)]
          (if (and (= c \%) (< (inc i) (count fmt)))
            (let [d (.charAt fmt (inc i))]
              (case d
                \% (do (.append sb "%") (recur (+ i 2) args))
                (\s \I \L) (do (when (empty? args)
                                 (err/throw! "22023" "too few arguments for format()"))
                               (let [[v t] a]
                                 (.append sb (case d
                                               \s (or (text v t) "")
                                               \I (if (nil? v)
                                                    (err/throw! "22004" "null values cannot be formatted as an SQL identifier")
                                                    (quote-ident (text v t)))
                                               \L (if (nil? v) "NULL" (quote-literal (text v t))))))
                               (recur (+ i 2) more))
                (err/throw! "22023" "unrecognized format() type specifier \"%s\"" d)))
            (do (.append sb c) (recur (inc i) args))))))))

(defn- md5
  [^String s]
  (let [d (.digest (java.security.MessageDigest/getInstance "MD5") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

;; numbers

(defn- round-numeric
  ^BigDecimal [^BigDecimal v n mode]
  (let [r (.setScale v (int n) ^RoundingMode mode)]
    (if (neg? (long n)) (.setScale r 0) r)))

(defn- float-or-numeric
  "applies a double function, or a BigDecimal function for numeric input"
  [xs fname dbl-f bd-f]
  (arity fname xs 1)
  (let [t (numeric-or-float (:type (first xs)))]
    (strict xs t (if (= t :numeric) #(bd-f (bd %)) #(dbl-f (double %))))))

(defn- check-positive-log
  [v zero-msg]
  (cond
    (zero? (double v)) (err/throw! "2201E" "cannot take logarithm of zero")
    (neg? (double v)) (err/throw! "2201E" (or zero-msg "cannot take logarithm of a negative number"))
    :else v))

(defn- bd-ln
  ^BigDecimal [^BigDecimal v]
  (numeric-scale (BigDecimal. (Math/log (.doubleValue v)) mc) v))

(defn- division-by-zero
  []
  (err/throw! "22012" "division by zero"))

;; dates

(defn- ldt
  "wall clock time of a stored timestamp or date"
  ^LocalDateTime [v]
  (cond
    (instance? Timestamp v) (.toLocalDateTime ^Timestamp v)
    (instance? java.sql.Date v) (.atStartOfDay (.toLocalDate ^java.sql.Date v))
    :else (err/throw! "42883" "function does not accept %s" (class v))))

(defn- micros-of
  ^long [^LocalDateTime t]
  (quot (.getNano t) 1000))

(defn- epoch-seconds
  "seconds since 1970 as numeric; timestamps without a zone count as utc"
  [v t]
  (let [[secs micros] (if (= t :timestamptz)
                        (let [i (.toInstant ^Timestamp v)] [(.getEpochSecond i) (quot (.getNano i) 1000)])
                        (let [l (ldt v)] [(.toEpochSecond l ZoneOffset/UTC) (micros-of l)]))]
    (.add (BigDecimal/valueOf (long secs)) (BigDecimal/valueOf (long micros) 6))))

(defn- field-name
  [f]
  (let [f (str/lower-case (str f))]
    (case f
      ("year" "years") "year"
      ("month" "months" "mon" "mons") "month"
      ("day" "days") "day"
      ("hour" "hours") "hour"
      ("minute" "minutes" "min" "mins") "minute"
      ("second" "seconds" "sec" "secs") "second"
      ("millisecond" "milliseconds") "milliseconds"
      ("microsecond" "microseconds") "microseconds"
      f)))

(defn- extract-datetime
  "extract(field from timestamp/date) as numeric"
  [field v t]
  (let [l (ldt v)
        whole #(BigDecimal/valueOf (long %))
        date? (= t :date)
        time-field #(if date?
                      (err/throw! "0A000" "unit \"%s\" not supported for type date" field)
                      %)]
    (case (field-name field)
      "year" (whole (.getYear l))
      "month" (whole (.getMonthValue l))
      "day" (whole (.getDayOfMonth l))
      "hour" (time-field (whole (.getHour l)))
      "minute" (time-field (whole (.getMinute l)))
      "second" (time-field (.add (whole (.getSecond l)) (BigDecimal/valueOf (micros-of l) 6)))
      "milliseconds" (time-field (.add (whole (* 1000 (.getSecond l))) (BigDecimal/valueOf (micros-of l) 3)))
      "microseconds" (time-field (whole (+ (* 1000000 (.getSecond l)) (micros-of l))))
      "dow" (whole (mod (.getValue (.getDayOfWeek l)) 7))
      "isodow" (whole (.getValue (.getDayOfWeek l)))
      "doy" (whole (.getDayOfYear l))
      "week" (whole (.get l IsoFields/WEEK_OF_WEEK_BASED_YEAR))
      "isoyear" (whole (.get l IsoFields/WEEK_BASED_YEAR))
      "quarter" (whole (inc (quot (dec (.getMonthValue l)) 3)))
      "decade" (whole (Math/floorDiv (long (.getYear l)) 10))
      "century" (whole (let [y (.getYear l)] (if (pos? y) (quot (+ y 99) 100) (- (quot (- 99 y) 100)))))
      "millennium" (whole (let [y (.getYear l)] (if (pos? y) (quot (+ y 999) 1000) (- (quot (- 999 y) 1000)))))
      "julian" (whole (+ 2440588 (.toEpochDay (.toLocalDate l))))
      "epoch" (if date?
                (whole (* 86400 (.toEpochDay (.toLocalDate l))))
                (epoch-seconds v t))
      (err/throw! "22023" "unit \"%s\" not recognized for type %s" field (types/type-name t)))))

(defn- extract-interval
  [field v]
  (let [{:keys [months days micros]} v
        whole #(BigDecimal/valueOf (long %))
        usecs (rem micros 60000000)]
    (case (field-name field)
      "year" (whole (quot months 12))
      "month" (whole (rem months 12))
      "day" (whole days)
      "hour" (whole (quot micros 3600000000))
      "minute" (whole (quot (rem micros 3600000000) 60000000))
      "second" (BigDecimal/valueOf (long usecs) 6)
      "milliseconds" (BigDecimal/valueOf (long usecs) 3)
      "microseconds" (whole usecs)
      "quarter" (whole (inc (quot (rem months 12) 3)))
      "decade" (whole (quot months 120))
      "century" (whole (quot months 1200))
      "millennium" (whole (quot months 12000))
      ;; a year is 365.25 days and a month a twelfth of that
      "epoch" (.add (.add (BigDecimal/valueOf (* (quot months 12) 31557600))
                          (BigDecimal/valueOf (* (rem months 12) 2592000)))
                    (.add (BigDecimal/valueOf (* days 86400))
                          (BigDecimal/valueOf (long micros) 6)))
      (err/throw! "22023" "unit \"%s\" not supported for type interval" field))))

(defn- extract-value
  [field v t]
  (if (= t :interval) (extract-interval field v) (extract-datetime field v t)))

(defn- truncate-ldt
  ^LocalDateTime [field ^LocalDateTime l]
  (let [day (.truncatedTo l ChronoUnit/DAYS)
        year-start #(LocalDateTime/of (int %) 1 1 0 0)]
    (case (field-name field)
      "microseconds" l
      "milliseconds" (.truncatedTo l ChronoUnit/MILLIS)
      "second" (.truncatedTo l ChronoUnit/SECONDS)
      "minute" (.truncatedTo l ChronoUnit/MINUTES)
      "hour" (.truncatedTo l ChronoUnit/HOURS)
      "day" day
      "week" (.minusDays day (dec (.getValue (.getDayOfWeek l))))
      "month" (.withDayOfMonth day 1)
      "quarter" (.withMonth (.withDayOfMonth day 1) (inc (* 3 (quot (dec (.getMonthValue l)) 3))))
      "year" (year-start (.getYear l))
      "decade" (year-start (* 10 (Math/floorDiv (long (.getYear l)) 10)))
      "century" (year-start (inc (* 100 (quot (dec (.getYear l)) 100))))
      "millennium" (year-start (inc (* 1000 (quot (dec (.getYear l)) 1000))))
      (err/throw! "22023" "unit \"%s\" not recognized for type timestamp without time zone" field))))

(defn- truncate-interval
  [field {:keys [months days micros]}]
  (let [f (field-name field)
        keep-micros (fn [unit] (* unit (quot micros unit)))]
    (case f
      "microseconds" (interval/->Interval months days micros)
      "milliseconds" (interval/->Interval months days (keep-micros 1000))
      "second" (interval/->Interval months days (keep-micros 1000000))
      "minute" (interval/->Interval months days (keep-micros 60000000))
      "hour" (interval/->Interval months days (keep-micros 3600000000))
      "day" (interval/->Interval months days 0)
      "month" (interval/->Interval months 0 0)
      "quarter" (interval/->Interval (* 3 (quot months 3)) 0 0)
      "year" (interval/->Interval (* 12 (quot months 12)) 0 0)
      "decade" (interval/->Interval (* 120 (quot months 120)) 0 0)
      "century" (interval/->Interval (* 1200 (quot months 1200)) 0 0)
      "millennium" (interval/->Interval (* 12000 (quot months 12000)) 0 0)
      (err/throw! "22023" "unit \"%s\" not supported for type interval" field))))

(defn- age
  "symbolic difference in years, months, days and time, as postgres computes it"
  [^LocalDateTime a ^LocalDateTime b]
  (let [negative (.isBefore a b)
        [a b] (if negative [b a] [a b])
        fields (fn [^LocalDateTime t] [(.getYear t) (.getMonthValue t) (.getDayOfMonth t) (.getHour t) (.getMinute t) (.getSecond t) (micros-of t)])
        [y1 mo1 d1 h1 mi1 s1 u1] (fields a)
        [y2 mo2 d2 h2 mi2 s2 u2] (fields b)
        borrow (fn [v limit up] (if (neg? v) [(+ v limit) (dec up)] [v up]))
        u (- u1 u2) s (- s1 s2) mi (- mi1 mi2) h (- h1 h2) d (- d1 d2) mo (- mo1 mo2) y (- y1 y2)
        [u s] (borrow u 1000000 s)
        [s mi] (borrow s 60 mi)
        [mi h] (borrow mi 60 h)
        [h d] (borrow h 24 d)
        ;; days borrow the length of the earlier month
        [d mo] (borrow d (.lengthOfMonth (LocalDate/of (int y2) (int mo2) 1)) mo)
        [mo y] (borrow mo 12 y)
        v (interval/->Interval (+ (* 12 y) mo) d (+ (* h 3600000000) (* mi 60000000) (* s 1000000) u))]
    (if negative (interval/negate v) v)))

(def ^:private month-names
  (mapv #(.getDisplayName (java.time.Month/of %) TextStyle/FULL Locale/ENGLISH) (range 1 13)))

(def ^:private day-names
  (mapv #(.getDisplayName (DayOfWeek/of %) TextStyle/FULL Locale/ENGLISH) [7 1 2 3 4 5 6]))

(defn- cased
  "applies the case of a template word such as Month, MONTH or month"
  [^String template ^String s]
  (cond
    (= template (str/upper-case template)) (str/upper-case s)
    (= template (str/lower-case template)) (str/lower-case s)
    :else s))

(def ^:private datetime-tokens
  ["HH24" "HH12" "HH" "MI" "SS" "MS" "US" "AM" "am" "PM" "pm" "A.M." "P.M." "YYYY" "YYY" "YY" "Y,YYY"
   "MONTH" "Month" "month" "MON" "Mon" "mon" "MM" "DAY" "Day" "day" "DY" "Dy" "dy" "DDD" "DD" "D" "IW" "ID" "Q" "TZ" "tz" "OF"])

(defn- format-tokens
  "splits a to_char/to_timestamp template into tokens, literal text and FM flags"
  [^String fmt]
  (loop [i 0 out []]
    (if (>= i (count fmt))
      out
      (let [rest (subs fmt i)]
        (cond
          (str/starts-with? rest "\"")
          (let [end (or (str/index-of fmt "\"" (inc i)) (count fmt))]
            (recur (inc end) (conj out [:lit (subs fmt (inc i) end)])))
          (str/starts-with? rest "FM") (recur (+ i 2) (conj out [:fm]))
          :else (if-let [tok (some #(when (str/starts-with? rest %) %) datetime-tokens)]
                  (recur (+ i (count tok)) (conj out [:tok tok]))
                  (recur (inc i) (conj out [:lit (subs fmt i (inc i))]))))))))

(defn- to-char-datetime
  [v t ^String fmt]
  (let [l (ldt v)
        hour12 (let [h (mod (.getHour l) 12)] (if (zero? h) 12 h))
        pm (>= (.getHour l) 12)
        sb (StringBuilder.)]
    (reduce (fn [fm [kind s]]
              (if (= kind :fm)
                true
                (do
                  (.append sb
                           (if (= kind :lit)
                             s
                             (let [num (fn [n width] (if fm (str n) (format (str "%0" width "d") n)))
                                   word (fn [w] (if fm w (format "%-9s" w)))]
                               (case s
                                 "HH24" (num (.getHour l) 2)
                                 ("HH12" "HH") (num hour12 2)
                                 "MI" (num (.getMinute l) 2)
                                 "SS" (num (.getSecond l) 2)
                                 "MS" (num (quot (micros-of l) 1000) 3)
                                 "US" (num (micros-of l) 6)
                                 ("AM" "PM") (if pm "PM" "AM")
                                 ("am" "pm") (if pm "pm" "am")
                                 ("A.M." "P.M.") (if pm "P.M." "A.M.")
                                 "YYYY" (num (.getYear l) 4)
                                 "Y,YYY" (let [y (.getYear l)] (format "%d,%03d" (quot y 1000) (rem y 1000)))
                                 "YYY" (num (mod (.getYear l) 1000) 3)
                                 "YY" (num (mod (.getYear l) 100) 2)
                                 ("MONTH" "Month" "month") (cased s (word (month-names (dec (.getMonthValue l)))))
                                 ("MON" "Mon" "mon") (cased s (subs (month-names (dec (.getMonthValue l))) 0 3))
                                 "MM" (num (.getMonthValue l) 2)
                                 ("DAY" "Day" "day") (cased s (word (day-names (mod (.getValue (.getDayOfWeek l)) 7))))
                                 ("DY" "Dy" "dy") (cased s (subs (day-names (mod (.getValue (.getDayOfWeek l)) 7)) 0 3))
                                 "DDD" (num (.getDayOfYear l) 3)
                                 "DD" (num (.getDayOfMonth l) 2)
                                 "D" (str (inc (mod (.getValue (.getDayOfWeek l)) 7)))
                                 "ID" (str (.getValue (.getDayOfWeek l)))
                                 "IW" (num (.get l IsoFields/WEEK_OF_WEEK_BASED_YEAR) 2)
                                 "Q" (str (inc (quot (dec (.getMonthValue l)) 3)))
                                 ("TZ" "tz" "OF") (if (= t :timestamptz)
                                                    (let [z (.getRules (ZoneId/systemDefault))
                                                          off (.getOffset z (.toInstant ^Timestamp v))]
                                                      (cond-> (str/replace (str off) "Z" "+00")
                                                        (= s "tz") str/lower-case))
                                                    "")))))
                  false)))
            false
            (format-tokens fmt))
    (str sb)))

(defn- to-char-number
  "to_char for numbers with the 9, 0, '.', ',' and FM template codes"
  [v ^String fmt]
  (let [fm (str/starts-with? fmt "FM")
        fmt (if fm (subs fmt 2) fmt)
        [int-part frac-part] (str/split fmt #"[.D]" 2)
        frac-digits (count (re-seq #"[90]" (or frac-part "")))
        n (.setScale (bd v) (int frac-digits) RoundingMode/HALF_UP)
        neg (neg? (.signum n))
        [digits frac] (str/split (.toPlainString (.abs n)) #"\." 2)
        slots (count (re-seq #"[90]" int-part))]
    (if (> (count digits) (max slots 1))
      (str (if fm "" " ") (apply str (repeat slots "#")) (when frac-part (str "." (apply str (repeat frac-digits "#")))))
      (let [padded (str (apply str (repeat (- slots (count digits)) " ")) digits)
            first-zero (or (str/index-of int-part "0") slots)
            out (loop [[c & more] int-part [d & ds :as digs] (seq padded) i 0 sb (StringBuilder.)]
                  (cond
                    (nil? c) (str sb)
                    (#{\9 \0} c) (recur more ds (inc i) (.append sb (if (and (= d \space) (>= i (count (re-seq #"[90]" (subs int-part 0 (min first-zero (count int-part))))))) \0 d)))
                    (#{\, \G} c) (recur more digs i (.append sb (if (= (first digs) \space) " " ",")))
                    :else (recur more digs i (.append sb c))))
            body (str out (when frac-part (str "." (or frac ""))))
            body (str/replace body #"^( *)" (fn [[_ sp]] (str sp (if neg "-" " "))))]
        (if fm (str/trim body) body)))))

(defn- parse-with-template
  "to_timestamp/to_date text parsing for the common template codes"
  [^String s ^String fmt]
  (let [tokens (format-tokens fmt)
        groups (atom [])
        pattern (str/join (for [[kind tok] tokens]
                            (case kind
                              :fm ""
                              :lit (if (str/blank? tok) "\\s*" (Pattern/quote tok))
                              (do (swap! groups conj tok)
                                  (case tok
                                    ("YYYY") "(\\d{1,4})"
                                    ("YY") "(\\d{1,2})"
                                    ("MONTH" "Month" "month") "([A-Za-z]+)\\s*"
                                    ("MON" "Mon" "mon") "([A-Za-z]{3})"
                                    ("DAY" "Day" "day" "DY" "Dy" "dy") "([A-Za-z]+)\\s*"
                                    ("AM" "PM" "am" "pm") "([AaPp][Mm])"
                                    ("MS") "(\\d{1,3})"
                                    ("US") "(\\d{1,6})"
                                    ("TZ" "tz" "OF") "([+-]\\d{2}(?::?\\d{2})?|Z|UTC)"
                                    "(\\d{1,3})")))))
        m (re-matcher (re-pattern (str "(?i)\\s*" pattern ".*")) s)]
    (when-not (.matches m)
      (err/throw! "22007" "invalid value \"%s\" for \"%s\"" s fmt))
    (let [vals (zipmap @groups (map #(.group m (int %)) (range 1 (inc (count @groups)))))
          num #(some-> (get vals %) parse-long)
          month (or (num "MM")
                    (some->> (or (get vals "MON") (get vals "Mon") (get vals "mon") (get vals "MONTH") (get vals "Month") (get vals "month"))
                             str/lower-case
                             (#(first (keep-indexed (fn [i n] (when (str/starts-with? (str/lower-case n) (subs % 0 3)) (inc i))) month-names)))))
          year (or (num "YYYY") (some-> (num "YY") (#(if (< % 70) (+ 2000 %) (+ 1900 %)))) 1)
          hour (or (num "HH24")
                   (let [h (or (num "HH12") (num "HH"))
                         ampm (some-> (some #(get vals %) ["AM" "PM" "am" "pm"]) str/lower-case)]
                     (when h (cond (and (= ampm "pm") (< h 12)) (+ h 12) (and (= ampm "am") (= h 12)) 0 :else h)))
                   0)
          micros (or (num "US") (some-> (get vals "MS") (#(* 1000 (parse-long %)))) 0)]
      {:ldt (LocalDateTime/of (int year) (int (or month 1)) (int (or (num "DD") 1)) (int hour)
                              (int (or (num "MI") 0)) (int (or (num "SS") 0)) (int (* 1000 micros)))
       :offset (some #(get vals %) ["TZ" "tz" "OF"])})))

(defn- zone
  ^ZoneId [^String z]
  (try
    (case (str/upper-case z)
      ("UTC" "GMT" "Z") ZoneOffset/UTC
      (ZoneId/of z))
    (catch Exception _
      (err/throw! "22023" "time zone \"%s\" not recognized" z))))

(defn at-time-zone
  "x AT TIME ZONE z: timestamptz to wall time in z, or wall time in z to timestamptz"
  [v t z]
  (if (= t :timestamptz)
    (Timestamp/valueOf (LocalDateTime/ofInstant (.toInstant ^Timestamp v) (zone z)))
    (Timestamp/from (.toInstant (.atZone (ldt v) (zone z))))))

(defn- now-instant
  ^Timestamp []
  (Timestamp/from (.truncatedTo (Instant/now) ChronoUnit/MICROS)))

;; registry

(def ^:private text-first
  "functions whose first argument must be text"
  #{"length" "char_length" "character_length" "octet_length" "substring" "substr" "strpos" "btrim" "ltrim" "rtrim"
    "initcap" "replace" "translate" "split_part" "left" "right" "lpad" "rpad" "repeat" "reverse" "starts_with"
    "md5" "ascii" "quote_ident" "regexp_replace" "regexp_match" "regexp_like" "regexp_split_to_array" "string_to_array"})

(defn compile-function
  "compiles a call to a built-in scalar function, or returns nil when fname is not one"
  [fname xs]
  (let [ts (mapv :type xs)
        t0 (first ts)]
    ;; postgres has no implicit cast from other types to text for these
    (when (and (text-first fname) (seq ts) (not (or (#{:unknown :dynamic} t0) (= :string (types/category t0)))))
      (no-function fname xs))
    (case fname
      ;; strings
      ("length" "char_length" "character_length")
      (do (arity fname xs 1) (strict xs :int4 #(int (code-points (if (= t0 :bpchar) (str/trimr %) (types/text-form %))))))
      "octet_length" (do (arity fname xs 1) (strict xs :int4 #(int (count (.getBytes (types/text-form %) "UTF-8")))))
      ("substring" "substr")
      (if (and (= 2 (count xs)) (= "substring" fname) (#{:unknown :text :varchar :bpchar} (second ts)))
        (strict xs :text #(regex-substring (types/text-form %1) %2))
        (do (arity fname xs 2 3)
            (let [fs (mapv :f xs)]
              {:type :text
               :f (fn [r c]
                    (let [s (some-> ((fs 0) r c) types/text-form)
                          from ((fs 1) r c)
                          len (when (= 3 (count fs)) ((fs 2) r c))]
                      (when (and s from (or (= 2 (count fs)) len))
                        (substring s from len))))})))
      "strpos" (do (arity fname xs 2) (strict xs :int4 #(int (inc (or (str/index-of (types/text-form %1) (types/text-form %2)) -1)))))
      ;; position(sub in s), passed as (sub, s)
      "position" (do (arity fname xs 2) (strict xs :int4 #(int (inc (or (str/index-of (types/text-form %2) (types/text-form %1)) -1)))))
      ("btrim" "ltrim" "rtrim")
      (do (arity fname xs 1 2)
          (let [mode ({"btrim" :both "ltrim" :leading "rtrim" :trailing} fname)]
            (if (= 1 (count xs))
              (strict xs :text #(trim-chars (types/text-form %) " " mode))
              (strict xs :text #(trim-chars (types/text-form %1) %2 mode)))))
      "initcap" (do (arity fname xs 1) (strict xs :text #(initcap (types/text-form %))))
      "concat" (lenient xs :text (fn [& vs] (apply str (map #(or (text %1 %2) "") vs ts))))
      "concat_ws" (do (when (empty? xs) (no-function fname xs))
                      (lenient xs :text (fn [sep & vs]
                                          (when (some? sep)
                                            (str/join sep (keep identity (map text vs (rest ts))))))))
      "replace" (do (arity fname xs 3) (strict xs :text #(if (empty? %2) %1 (str/replace %1 %2 %3))))
      "translate" (do (arity fname xs 3)
                      (strict xs :text (fn [s from to]
                                         (apply str (keep (fn [c]
                                                            (if-let [i (str/index-of from (str c))]
                                                              (when (< i (count to)) (.charAt ^String to (int i)))
                                                              c))
                                                          s)))))
      "split_part" (do (arity fname xs 3) (strict xs :text split-part))
      ("left" "right")
      (do (arity fname xs 2)
          (strict xs :text (fn [s n]
                             (let [len (code-points s)
                                   n (long n)
                                   k (if (neg? n) (max 0 (+ len n)) (min n len))]
                               (if (= fname "left") (cp-sub s 0 k) (cp-sub s (- len k) len))))))
      ("lpad" "rpad")
      (do (arity fname xs 2 3)
          (let [left? (= fname "lpad")]
            (if (= 2 (count xs))
              (strict xs :text #(pad %1 %2 " " left?))
              (strict xs :text #(pad %1 %2 %3 left?)))))
      "repeat" (do (arity fname xs 2) (strict xs :text #(apply str (repeat (max 0 (long %2)) %1))))
      "reverse" (do (arity fname xs 1) (strict xs :text #(str (.reverse (StringBuilder. (str %))))))
      "starts_with" (do (arity fname xs 2) (strict xs :bool #(str/starts-with? %1 %2)))
      "md5" (do (arity fname xs 1) (strict xs :text #(md5 (types/text-form %))))
      "chr" (do (arity fname xs 1)
                (strict xs :text #(if (pos? (long %))
                                    (String. (Character/toChars (int %)))
                                    (err/throw! "54000" "null character not permitted"))))
      "ascii" (do (arity fname xs 1) (strict xs :int4 #(int (if (empty? %) 0 (.codePointAt ^String % 0)))))
      "to_hex" (do (arity fname xs 1) (strict xs :text #(Long/toHexString (long %))))
      "quote_ident" (do (arity fname xs 1) (strict xs :text quote-ident))
      "quote_literal" (do (arity fname xs 1) (strict xs :text #(quote-literal (text % t0))))
      "quote_nullable" (do (arity fname xs 1) (lenient xs :text #(if (nil? %) "NULL" (quote-literal (text % t0)))))
      "format" (do (when (empty? xs) (no-function fname xs))
                   (lenient xs :text (fn [fmt & vs] (when fmt (format-text fmt (map vector vs (rest ts)))))))
      "regexp_replace" (do (arity fname xs 3 4) (strict xs :text regexp-replace))
      "regexp_match" (do (arity fname xs 2 3) (strict xs (types/array-of :text) regexp-match))
      "regexp_like" (do (arity fname xs 2 3) (strict xs :bool (fn [s p & [flags]] (.find (.matcher (regex p flags) ^String s)))))
      "regexp_split_to_array" (do (arity fname xs 2 3)
                                  (strict xs (types/array-of :text) (fn [s p & [flags]] (vec (.split (regex p flags) ^String s -1)))))
      "string_to_array"
      (do (arity fname xs 2 3)
          (let [fs (mapv :f xs)]
            {:type (types/array-of :text)
             :f (fn [r c]
                  (when-some [s ((fs 0) r c)]
                    (let [d ((fs 1) r c)
                          null-str (when (= 3 (count fs)) ((fs 2) r c))
                          parts (cond
                                  (empty? s) []
                                  (nil? d) (mapv str s)
                                  (empty? d) [s]
                                  :else (str/split s (re-pattern (Pattern/quote d)) -1))]
                      (mapv #(when-not (= % null-str) %) parts))))}))

      ;; numbers
      "abs" (do (arity fname xs 1)
                (strict xs (if (#{:unknown :dynamic} t0) :float8 t0)
                        #(cond (instance? BigDecimal %) (.abs ^BigDecimal %)
                               (int-type? t0) (int-of t0 (Math/abs (long %)))
                               :else (Math/abs (double %)))))
      ("ceil" "ceiling") (float-or-numeric xs fname #(Math/ceil %) #(.setScale ^BigDecimal % 0 RoundingMode/CEILING))
      "floor" (float-or-numeric xs fname #(Math/floor %) #(.setScale ^BigDecimal % 0 RoundingMode/FLOOR))
      ("round" "trunc")
      (let [mode (if (= fname "round") RoundingMode/HALF_UP RoundingMode/DOWN)]
        (arity fname xs 1 2)
        (if (= 2 (count xs))
          (strict xs :numeric #(round-numeric (bd %1) %2 mode))
          (float-or-numeric xs fname
                            (if (= fname "round") #(Math/rint %) #(if (neg? %) (Math/ceil %) (Math/floor %)))
                            #(round-numeric % 0 mode))))
      "sign" (float-or-numeric xs fname #(Math/signum (double %)) #(BigDecimal/valueOf (long (.signum ^BigDecimal %))))
      "sqrt" (float-or-numeric xs fname
                               #(if (neg? %) (err/throw! "2201F" "cannot take square root of a negative number") (Math/sqrt %))
                               #(if (neg? (.signum ^BigDecimal %))
                                  (err/throw! "2201F" "cannot take square root of a negative number")
                                  (numeric-scale (.sqrt ^BigDecimal % mc) %)))
      "cbrt" (do (arity fname xs 1) (strict xs :float8 #(Math/cbrt (double %))))
      "exp" (float-or-numeric xs fname #(Math/exp %) #(numeric-scale (BigDecimal. (Math/exp (.doubleValue ^BigDecimal %)) mc) %))
      "ln" (float-or-numeric xs fname #(Math/log (check-positive-log % nil)) #(bd-ln (check-positive-log % nil)))
      "log" (if (= 2 (count xs))
              (strict xs :numeric (fn [b x]
                                    (check-positive-log b nil)
                                    (check-positive-log x nil)
                                    (numeric-scale (BigDecimal. (/ (Math/log (double x)) (Math/log (double b))) mc) (bd b) (bd x))))
              (float-or-numeric xs fname #(Math/log10 (check-positive-log % nil))
                                #(numeric-scale (BigDecimal. (Math/log10 (.doubleValue ^BigDecimal (check-positive-log % nil))) mc) %)))
      ("power" "pow" "^")
      (do (arity fname xs 2)
          (if (some #{:numeric} ts)
            (strict xs :numeric (fn [a b]
                                  (let [a (bd a) b (bd b)]
                                    (if (and (zero? (.signum (.remainder b BigDecimal/ONE))) (< (.abs b) 1000M))
                                      (let [n (.intValue b)
                                            p (if (neg? n) (.divide BigDecimal/ONE (.pow a (- n) mc) mc) (.pow a n mc))]
                                        (numeric-scale p a))
                                      (numeric-scale (BigDecimal. (Math/pow (.doubleValue a) (.doubleValue b)) mc) a)))))
            (strict xs :float8 #(Math/pow (double %1) (double %2)))))
      "mod" (do (arity fname xs 2)
                (let [t (cond (some #{:numeric :float4 :float8 :unknown} ts) :numeric
                              (some #{:int8} ts) :int8
                              (some #{:int4} ts) :int4
                              :else :int2)]
                  (strict xs t (fn [a b]
                                 (if (= t :numeric)
                                   (if (zero? (.signum (bd b))) (division-by-zero) (.remainder (bd a) (bd b)))
                                   (if (zero? (long b)) (division-by-zero) (int-of t (rem (long a) (long b)))))))))
      "div" (do (arity fname xs 2)
                (strict xs :numeric #(if (zero? (.signum (bd %2)))
                                       (division-by-zero)
                                       (.setScale (.divideToIntegralValue (bd %1) (bd %2)) 0))))
      ("gcd" "lcm")
      (do (arity fname xs 2)
          (let [t (if (some #{:int8} ts) :int8 :int4)
                g (fn [a b] (.longValue (.gcd (biginteger a) (biginteger b))))]
            (strict xs t (fn [a b]
                           (int-of t (if (= fname "gcd")
                                       (g a b)
                                       (if (or (zero? (long a)) (zero? (long b))) 0 (Math/abs (quot (* (long a) (long b)) (g a b))))))))))
      "pi" (do (arity fname xs 0) (strict xs :float8 (constantly Math/PI)))
      "random" (do (arity fname xs 0) {:type :float8 :f (fn [_ _] (Math/random))})
      ("degrees" "radians" "sin" "cos" "tan" "asin" "acos" "atan" "cot")
      (do (arity fname xs 1)
          (strict xs :float8 (let [f (case fname
                                       "degrees" #(Math/toDegrees %) "radians" #(Math/toRadians %)
                                       "sin" #(Math/sin %) "cos" #(Math/cos %) "tan" #(Math/tan %)
                                       "asin" #(Math/asin %) "acos" #(Math/acos %) "atan" #(Math/atan %)
                                       "cot" #(/ 1.0 (Math/tan %)))]
                               #(f (double %)))))
      "atan2" (do (arity fname xs 2) (strict xs :float8 #(Math/atan2 (double %1) (double %2))))
      "width_bucket"
      (do (arity fname xs 4)
          (strict xs :int4 (fn [x lo hi n]
                             (let [[x lo hi] (map double [x lo hi])
                                   n (long n)]
                               (when (<= n 0) (err/throw! "2201G" "count must be greater than zero"))
                               (int (cond
                                      (< x lo) 0
                                      (>= x hi) (inc n)
                                      :else (inc (long (Math/floor (/ (* (- x lo) n) (- hi lo)))))))))))
      "scale" (do (arity fname xs 1) (strict xs :int4 #(int (max 0 (.scale (bd %))))))
      "trim_scale" (do (arity fname xs 1) (strict xs :numeric #(let [s (.stripTrailingZeros (bd %))] (if (neg? (.scale s)) (.setScale s 0) s))))

      ;; date and time
      ("extract" "date_part")
      (do (arity fname xs 2)
          (strict xs (if (= fname "extract") :numeric :float8)
                  (let [vt (second ts)]
                    (if (= fname "extract")
                      #(extract-value %1 %2 vt)
                      #(.doubleValue ^BigDecimal (extract-value %1 %2 vt))))))
      "date_trunc"
      (do (arity fname xs 2)
          (let [vt (second ts)
                rt (case vt (:timestamp :interval) vt :timestamptz)]
            (strict xs rt (fn [field v]
                            (if (= vt :interval)
                              (truncate-interval field v)
                              (Timestamp/valueOf (truncate-ldt field (ldt v))))))))
      "age"
      (do (arity fname xs 1 2)
          (if (= 1 (count xs))
            {:type :interval
             :f (let [f (:f (first xs))]
                  (fn [r c] (when-some [v (f r c)] (age (.atStartOfDay (.toLocalDate (ldt (:now c)))) (ldt v)))))}
            (strict xs :interval #(age (ldt %1) (ldt %2)))))
      "make_date" (do (arity fname xs 3)
                      (strict xs :date #(try (java.sql.Date/valueOf (LocalDate/of (int %1) (int %2) (int %3)))
                                             (catch java.time.DateTimeException _
                                               (err/throw! "22008" "date field value out of range: %d-%02d-%02d" %1 %2 %3)))))
      "make_timestamp"
      (do (arity fname xs 6)
          (strict xs :timestamp (fn [y mo d h mi s]
                                  (let [micros (long (Math/round (* 1e6 (double s))))]
                                    (Timestamp/valueOf (.plus (LocalDateTime/of (int y) (int mo) (int d) (int h) (int mi))
                                                              micros ChronoUnit/MICROS))))))
      "make_interval"
      (do (when (> (count xs) 7) (no-function fname xs))
          (strict xs :interval (fn [& [y mo w d h mi s]]
                                 (interval/->Interval (+ (* 12 (long (or y 0))) (long (or mo 0)))
                                                      (+ (* 7 (long (or w 0))) (long (or d 0)))
                                                      (+ (* 3600000000 (long (or h 0))) (* 60000000 (long (or mi 0)))
                                                         (long (Math/round (* 1e6 (double (or s 0))))))))))
      "to_timestamp"
      (do (arity fname xs 1 2)
          (if (= 1 (count xs))
            (strict xs :timestamptz #(Timestamp/from (Instant/ofEpochSecond 0 (long (Math/round (* 1e9 (double %)))))))
            (strict xs :timestamptz (fn [s fmt]
                                      (let [{l :ldt off :offset} (parse-with-template s fmt)]
                                        (if off
                                          (Timestamp/from (.toInstant (.atOffset l (ZoneOffset/of (case (str/upper-case off) ("Z" "UTC") "Z" off)))))
                                          (Timestamp/valueOf l)))))))
      "to_date" (do (arity fname xs 2) (strict xs :date #(java.sql.Date/valueOf (.toLocalDate ^LocalDateTime (:ldt (parse-with-template %1 %2))))))
      "to_char"
      (do (arity fname xs 2)
          (strict xs :text (if (= :datetime (types/category t0))
                             #(to-char-datetime %1 t0 %2)
                             (if (= :numeric (types/category t0))
                               to-char-number
                               (fn [_ _] (err/unsupported "to_char for %s" (types/type-name t0)))))))
      ("clock_timestamp" "statement_timestamp") (do (arity fname xs 0) {:type :timestamptz :f (fn [_ _] (now-instant))})
      "transaction_timestamp" (do (arity fname xs 0) {:type :timestamptz :f (fn [_ ctx] (:now ctx))})
      "localtimestamp" (do (arity fname xs 0) {:type :timestamp :f (fn [_ ctx] (Timestamp/valueOf (ldt (:now ctx))))})
      "timezone" (do (arity fname xs 2)
                     (let [vt (second ts)] (strict xs (if (= vt :timestamptz) :timestamp :timestamptz) #(at-time-zone %2 vt %1))))

      ;; other
      ("num_nulls" "num_nonnulls")
      (lenient xs :int4 (fn [& vs] (int (count (filter (if (= fname "num_nulls") nil? some?) vs)))))
      ;; full text search, simple configuration only
      ("to_tsvector" "to_tsquery" "plainto_tsquery" "phraseto_tsquery" "websearch_to_tsquery")
      (let [f ({"to_tsvector" tsearch/to-tsvector "to_tsquery" tsearch/to-tsquery "plainto_tsquery" tsearch/plainto-tsquery
                "phraseto_tsquery" tsearch/phraseto-tsquery "websearch_to_tsquery" tsearch/websearch-to-tsquery} fname)]
        (arity fname xs 1 2)
        ;; without a configuration postgres uses default_text_search_config, english
        (when (= 1 (count xs)) (tsearch/check-config "english"))
        (strict xs (if (= fname "to_tsvector") :tsvector :tsquery) #(f %1 (types/text-form %2))))
      "@@" (let [[lt rt] ts
                 [xs flip] (cond
                             (and (= lt :tsvector) (#{:tsquery :unknown} rt)) [xs false]
                             (and (= lt :tsquery) (#{:tsvector :unknown} rt)) [xs true]
                             (and (= lt :unknown) (= rt :tsquery)) [xs false]
                             :else (no-function fname xs))
                 coerce (fn [v t] (if (string? v) (types/coerce v t nil) v))]
             (strict xs :bool (fn [a b]
                                (if flip
                                  (tsearch/match (coerce b :tsvector) a)
                                  (tsearch/match (coerce a :tsvector) (coerce b :tsquery))))))
      "pg_typeof" (do (arity fname xs 1)
                      {:type :text :f (constantly (if (#{:unknown :dynamic} t0) "unknown" (types/type-name t0)))})
      "uuid_generate_v4" (do (arity fname xs 0) {:type :uuid :f (fn [_ _] (java.util.UUID/randomUUID))})
      ("current_user" "session_user" "user") {:type :text :f (constantly "postgres")}
      "current_schema" (do (arity fname xs 0) {:type :text :f (fn [_ ctx] (first (names/path-schemas (:db ctx))))})
      "current_schemas" (do (arity fname xs 1)
                            (let [[f] (map :f xs)]
                              {:type (types/array-of :text)
                               :f (fn [row ctx]
                                    (when-some [implicit (f row ctx)]
                                      (vec (concat (when implicit ["pg_catalog"]) (names/path-schemas (:db ctx))))))}))
      ("current_database" "current_catalog") (do (arity fname xs 0) {:type :text :f (constantly "pg_tester")})
      "version" (do (arity fname xs 0) {:type :text :f (constantly "PostgreSQL 17.0 (pg-tester)")})
      "pg_backend_pid" (do (arity fname xs 0) {:type :int4 :f (constantly (int 1))})
      "to_regclass" (do (arity fname xs 1)
                        (let [[f] (map :f xs)]
                          {:type :text
                           :f (fn [row ctx]
                                (when-let [n (some-> (f row ctx) types/regclass-name)]
                                  (some-> (names/lookup (:db ctx) [:tables :views :sequences :indexes] n) names/display)))}))
      ;; advisory locks: one connection's view, held counts kept in the session
      ("pg_advisory_lock" "pg_advisory_xact_lock")
      (let [fs (mapv :f xs)]
        {:type :text
         :f (fn [row ctx]
              (when (= fname "pg_advisory_lock")
                (let [k (mapv #(% row ctx) fs)]
                  (swap! (:session ctx) update-in [:advisory k] (fnil inc 0))))
              nil)})
      ("pg_try_advisory_lock" "pg_try_advisory_xact_lock")
      (let [fs (mapv :f xs)]
        {:type :bool
         :f (fn [row ctx]
              (when (= fname "pg_try_advisory_lock")
                (let [k (mapv #(% row ctx) fs)]
                  (swap! (:session ctx) update-in [:advisory k] (fnil inc 0))))
              true)})
      "pg_advisory_unlock"
      (let [fs (mapv :f xs)]
        {:type :bool
         :f (fn [row ctx]
              (let [k (mapv #(% row ctx) fs)
                    held (get-in @(:session ctx) [:advisory k] 0)]
                (when (pos? held)
                  (swap! (:session ctx) update-in [:advisory k] dec))
                (pos? held)))})
      "pg_advisory_unlock_all" {:type :text :f (fn [_ ctx] (swap! (:session ctx) dissoc :advisory) nil)}
      nil)))
