(ns pg-tester.interval
  "interval values: months, days and microseconds kept apart, as postgres does"
  (:require [clojure.string :as str]
            [pg-tester.error :as err])
  (:import [java.math BigDecimal RoundingMode]))

(defrecord Interval [^long months ^long days ^long micros])

(def ^:private ^:const micros-per-second 1000000)
(def ^:private ^:const micros-per-day (* 86400 1000000))

(defn interval?
  [v]
  (instance? Interval v))

(defn- invalid
  [s]
  (err/throw! "22007" "invalid input syntax for type interval: \"%s\"" s))

(def ^:private units
  {"microsecond" [:micros 1] "microseconds" [:micros 1] "us" [:micros 1] "usec" [:micros 1] "usecs" [:micros 1]
   "millisecond" [:micros 1000] "milliseconds" [:micros 1000] "ms" [:micros 1000] "msec" [:micros 1000] "msecs" [:micros 1000]
   "second" [:micros micros-per-second] "seconds" [:micros micros-per-second] "sec" [:micros micros-per-second]
   "secs" [:micros micros-per-second] "s" [:micros micros-per-second]
   "minute" [:micros (* 60 micros-per-second)] "minutes" [:micros (* 60 micros-per-second)]
   "min" [:micros (* 60 micros-per-second)] "mins" [:micros (* 60 micros-per-second)] "m" [:micros (* 60 micros-per-second)]
   "hour" [:micros (* 3600 micros-per-second)] "hours" [:micros (* 3600 micros-per-second)]
   "hr" [:micros (* 3600 micros-per-second)] "hrs" [:micros (* 3600 micros-per-second)] "h" [:micros (* 3600 micros-per-second)]
   "day" [:days 1] "days" [:days 1] "d" [:days 1]
   "week" [:days 7] "weeks" [:days 7] "w" [:days 7]
   "month" [:months 1] "months" [:months 1] "mon" [:months 1] "mons" [:months 1]
   "year" [:months 12] "years" [:months 12] "yr" [:months 12] "yrs" [:months 12] "y" [:months 12]
   "decade" [:months 120] "decades" [:months 120]
   "century" [:months 1200] "centuries" [:months 1200]
   "millennium" [:months 12000] "millennia" [:months 12000]})

(defn- add-amount
  "adds n of a unit, spilling fractions to smaller units the way postgres does"
  [acc ^BigDecimal n [field size]]
  (let [total (.multiply n (BigDecimal/valueOf (long size)))
        whole (.setScale total 0 RoundingMode/DOWN)
        frac (.subtract total whole)]
    (case field
      :months (-> acc
                  (update :months + (.longValue whole))
                  ;; a fraction of a month is 30 days
                  (update :days-frac (fnil + 0M) (.multiply frac 30M)))
      :days (-> acc
                (update :days + (.longValue whole))
                (update :micros + (.longValue (.setScale (.multiply frac (BigDecimal/valueOf micros-per-day)) 0 RoundingMode/HALF_UP))))
      :micros (update acc :micros + (.longValue (.setScale total 0 RoundingMode/HALF_UP))))))

(defn- finish
  [{:keys [months days micros days-frac]}]
  (let [days-frac (or days-frac 0M)
        whole (.setScale ^BigDecimal days-frac 0 RoundingMode/DOWN)
        frac (.subtract ^BigDecimal days-frac whole)]
    (->Interval months
                (+ days (.longValue whole))
                (+ micros (.longValue (.setScale (.multiply frac (BigDecimal/valueOf micros-per-day)) 0 RoundingMode/HALF_UP))))))

(defn- time-micros
  "[-]hh:mm[:ss[.frac]] as microseconds"
  [s]
  (when-let [[_ sign h m sec] (re-matches #"([+-]?)(\d+):(\d+)(?::(\d+(?:\.\d+)?))?" s)]
    (let [v (+ (* (parse-long h) 3600 micros-per-second)
               (* (parse-long m) 60 micros-per-second)
               (if sec (.longValue (.setScale (.multiply (BigDecimal. ^String sec) (BigDecimal/valueOf micros-per-second)) 0 RoundingMode/HALF_UP)) 0))]
      (if (= sign "-") (- v) v))))

(defn- parse-iso
  [s]
  (when-let [[_ y mo d h mi sec] (re-matches #"(?i)P(?:(-?[\d.]+)Y)?(?:(-?[\d.]+)M)?(?:(-?[\d.]+)D)?(?:T(?:(-?[\d.]+)H)?(?:(-?[\d.]+)M)?(?:(-?[\d.]+)S)?)?" s)]
    (finish (reduce (fn [acc [v unit]] (if v (add-amount acc (BigDecimal. ^String v) (units unit)) acc))
                    {:months 0 :days 0 :micros 0}
                    [[y "year"] [mo "month"] [d "day"] [h "hour"] [mi "minute"] [sec "second"]]))))

(defn parse
  [^String s]
  (let [text (str/lower-case (str/trim s))]
    (or (when (str/starts-with? text "p") (parse-iso (str/upper-case text)))
        (let [ago? (str/ends-with? text " ago")
              text (if ago? (subs text 0 (- (count text) 4)) text)
              tokens (re-seq #"[+-]?\d+:\d+(?::\d+(?:\.\d+)?)?|[+-]?\d+(?:\.\d+)?|[+-]?\.\d+|[a-z]+" text)
              _ (when (or (empty? tokens) (not= (str/replace text #"\s+" "") (str/join tokens)))
                  (invalid s))
              acc (loop [acc {:months 0 :days 0 :micros 0} [t & more] tokens]
                    (cond
                      (nil? t) acc
                      (str/includes? t ":") (recur (update acc :micros + (time-micros t)) more)
                      (re-matches #"[+-]?\d*(\.\d+)?" t)
                      (let [unit (first more)]
                        (if (and unit (re-matches #"[a-z]+" unit))
                          (recur (add-amount acc (BigDecimal. ^String t) (or (units unit) (invalid s))) (rest more))
                          ;; a bare number is seconds
                          (recur (add-amount acc (BigDecimal. ^String t) (units "second")) more)))
                      :else (invalid s)))
              v (finish acc)]
          (if ago?
            (->Interval (- (:months v)) (- (:days v)) (- (:micros v)))
            v)))))

;; text

(defn- seconds-text
  [^long micros]
  (let [secs (quot micros micros-per-second)
        frac (rem micros micros-per-second)]
    (str (format "%02d" secs)
         (when (pos? frac)
           (str "." (str/replace (format "%06d" frac) #"0+$" ""))))))

(defn text
  "postgres style output, e.g. 1 year 2 mons -3 days +04:05:06"
  [^Interval v]
  (let [months (:months v)
        parts [[(quot months 12) "year" "years"]
               [(rem months 12) "mon" "mons"]
               [(:days v) "day" "days"]]
        sb (StringBuilder.)
        [before zero] (reduce (fn [[before zero] [n one many]]
                                (if (zero? n)
                                  [before zero]
                                  (do (when-not zero (.append sb " "))
                                      (.append sb (str (when (and before (pos? n)) "+") n " " (if (= 1 n) one many)))
                                      [(neg? n) false])))
                              [false true]
                              parts)
        micros (:micros v)]
    (when (or zero (not (zero? micros)))
      (let [a (Math/abs (long micros))]
        (when-not zero (.append sb " "))
        (.append sb (str (cond (neg? micros) "-" before "+" :else "")
                         (format "%02d:%02d:" (quot a (* 3600 micros-per-second)) (quot (rem a (* 3600 micros-per-second)) (* 60 micros-per-second)))
                         (seconds-text (rem a (* 60 micros-per-second)))))))
    (str sb)))

;; arithmetic

(defn compare-key
  "postgres compares intervals as if a month were 30 days"
  [^Interval v]
  (+ (* (+ (* (:months v) 30) (:days v)) micros-per-day) (:micros v)))

(defn plus
  [^Interval a ^Interval b]
  (->Interval (Math/addExact (long (:months a)) (long (:months b)))
              (Math/addExact (long (:days a)) (long (:days b)))
              (Math/addExact (long (:micros a)) (long (:micros b)))))

(defn negate
  [^Interval a]
  (->Interval (- (:months a)) (- (:days a)) (- (:micros a))))

(defn times
  "interval * factor, spilling fractional months to days and days to time"
  [^Interval a factor]
  (let [f (bigdec factor)]
    (finish (-> {:months 0 :days 0 :micros 0}
                (add-amount (.multiply (BigDecimal/valueOf (long (:months a))) f) [:months 1])
                (add-amount (.multiply (BigDecimal/valueOf (long (:days a))) f) [:days 1])
                (add-amount (.multiply (BigDecimal/valueOf (long (:micros a))) f) [:micros 1])))))

(defn add-to
  "adds an interval to a LocalDateTime: months, then days, then time"
  ^java.time.LocalDateTime [^java.time.LocalDateTime t ^Interval v]
  (-> t
      (.plusMonths (long (:months v)))
      (.plusDays (long (:days v)))
      (.plus (long (:micros v)) java.time.temporal.ChronoUnit/MICROS)))

(defn between
  "a - b for timestamps: days and time, never months"
  [^java.time.LocalDateTime a ^java.time.LocalDateTime b]
  (let [micros (.between java.time.temporal.ChronoUnit/MICROS b a)]
    (->Interval 0 (quot micros micros-per-day) (rem micros micros-per-day))))
