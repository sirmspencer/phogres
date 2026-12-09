(ns pg-tester.textsearch
  "full text search with postgres's simple configuration: tsvector and tsquery
  values, the default parser's common token kinds, and @@ matching"
  (:require [clojure.string :as str]
            [pg-tester.error :as err]))

;; values

(defn- quote-lexeme
  [s]
  (str "'" (str/replace s "'" "''") "'"))

(defrecord TsVector [entries]
  ;; entries: sorted map of lexeme -> sorted set of positions, empty when it has none
  Object
  (toString [_]
    (str/join " " (for [[lexeme ps] entries]
                    (str (quote-lexeme lexeme) (when (seq ps) (str ":" (str/join "," ps))))))))

(def ^:private priority {:or 1 :and 2 :phrase 3 :not 4 :lex 5})

(defn- query-text
  [[op & args :as node] parent]
  (let [wrap (fn [s p] (if (< p parent) (str "( " s " )") s))]
    (case op
      :lex (let [[lexeme prefix weights] args]
             (str (quote-lexeme lexeme) (when (or prefix (seq weights)) (str ":" (when prefix "*") weights))))
      :not (str "!" (query-text (first args) (priority :not)))
      :and (wrap (str (query-text (first args) 2) " & " (query-text (second args) 2)) 2)
      :or (wrap (str (query-text (first args) 1) " | " (query-text (second args) 1)) 1)
      :phrase (let [[n l r] args]
                (wrap (str (query-text l 3) (if (= 1 n) " <-> " (str " <" n "> ")) (query-text r 3)) 3)))))

(defrecord TsQuery [tree]
  ;; tree: [:lex lexeme prefix weights], [:and l r], [:or l r], [:not x], [:phrase n l r], or nil when empty
  Object
  (toString [_] (if tree (query-text tree 0) "")))

(defn tsvector? [v] (instance? TsVector v))
(defn tsquery? [v] (instance? TsQuery v))

;; tokenizing

(defn- alnum? [c] (and c (Character/isLetterOrDigit (char c))))
(defn- digit? [c] (and c (Character/isDigit (char c))))
(defn- has-letter? [s] (boolean (some #(Character/isLetter (char %)) s)))

(defn tokens
  "the words postgres's default parser finds in s, in order: words of letters and
  digits, hyphenated words (the whole word, then each part), signed numbers, and
  dotted forms such as hosts, emails, versions and decimals kept whole"
  [^String s]
  (let [n (count s)
        at (fn [i] (when (< -1 i n) (.charAt s (int i))))
        run-end (fn [i] (loop [j i] (if (alnum? (at j)) (recur (inc j)) j)))
        digits-end (fn [i] (loop [j i] (if (digit? (at j)) (recur (inc j)) j)))]
    (loop [i 0 out []]
      (if (>= i n)
        out
        (let [c (at i)]
          (cond
            ;; file paths
            (and (= c \/) (alnum? (at (inc i))) (not (alnum? (at (dec i)))))
            (let [j (loop [j i]
                      (if (and (= \/ (at j)) (alnum? (at (inc j))))
                        (recur (loop [k (run-end (inc j))]
                                 (if (and (#{\. \_ \-} (at k)) (alnum? (at (inc k)))) (recur (run-end (inc k))) k)))
                        j))]
              (recur j (conj out (subs s i j))))

            ;; signed integers and decimals
            (and (= c \-) (digit? (at (inc i))))
            (let [j (digits-end (inc i))
                  j (if (and (= \. (at j)) (digit? (at (inc j)))) (digits-end (inc j)) j)]
              (recur j (conj out (subs s i j))))

            (alnum? c)
            (let [j (run-end i)
                  dotted (loop [k j]
                           (if (and (#{\. \@} (at k)) (alnum? (at (inc k)))) (recur (run-end (inc k))) k))]
              (if (> dotted j)
                (recur dotted (conj out (subs s i dotted)))
                ;; a hyphenated word whose parts all have letters indexes the whole and each part
                (let [[parts end] (loop [parts [(subs s i j)] k j]
                                    (if (and (= \- (at k)) (alnum? (at (inc k))))
                                      (let [e (run-end (inc k))
                                            part (subs s (inc k) e)]
                                        (if (has-letter? part) (recur (conj parts part) e) [parts k]))
                                      [parts k]))]
                  (if (and (> (count parts) 1) (has-letter? (first parts)))
                    (recur end (into (conj out (subs s i end)) parts))
                    (recur j (conj out (subs s i j)))))))

            :else (recur (inc i) out)))))))

(defn- lexemes
  "the simple configuration's lexemes for text: each token in lower case"
  [s]
  (mapv str/lower-case (tokens s)))

(defn check-config
  [config]
  (when-not (#{"simple" "pg_catalog.simple"} (str/lower-case (str config)))
    (err/unsupported "text search configuration \"%s\" (only simple is supported)" config)))

;; tsvector

(defn- tsvector-of
  [pairs]
  (->TsVector (reduce (fn [m [lexeme p]] (update m lexeme (fnil conj (sorted-set)) p))
                      (sorted-map)
                      pairs)))

(defn to-tsvector
  [config text]
  (check-config config)
  (tsvector-of (map vector (lexemes text) (iterate inc 1))))

(defn parse-tsvector
  "tsvector input: lexemes, quoted or bare, each with optional positions; weights are ignored"
  [^String s]
  (let [items (re-seq #"'((?:[^']|'')*)'(?::([\d,A-Da-d]+))?|([^\s':]+)(?::([\d,A-Da-d]+))?" s)]
    (->TsVector (reduce (fn [m [_ quoted qpos bare bpos]]
                          (let [lexeme (if quoted (str/replace quoted "''" "'") bare)
                                ps (keep #(some-> (re-find #"\d+" %) parse-long) (some-> (or qpos bpos) (str/split #",")))]
                            (update m lexeme (fnil into (sorted-set)) ps)))
                        (sorted-map)
                        items))))

(defn concat-vectors
  "a || b: b's positions follow a's last"
  [a b]
  (let [shift (reduce max 0 (mapcat val (:entries a)))]
    (->TsVector (reduce (fn [m [lexeme ps]] (update m lexeme (fnil into (sorted-set)) (map #(+ shift %) ps)))
                        (:entries a)
                        (:entries b)))))

;; tsquery

(defn- syntax-error
  [s]
  (err/throw! "42601" "syntax error in tsquery: \"%s\"" s))

(defn- combine
  "an operator over two parts, either of which may have had no lexemes"
  [op l r]
  (cond (nil? l) r (nil? r) l :else (conj op l r)))

(defn- phrase-of
  [lexs prefix weights]
  (reduce (fn [acc lexeme] (combine [:phrase 1] acc [:lex lexeme prefix weights])) nil lexs))

(defn parse-tsquery
  "to_tsquery syntax. normalize runs each operand through the configuration, as
  to_tsquery does; the ::tsquery cast keeps operands as written"
  [^String s normalize]
  (let [n (count s)
        pos (volatile! 0)
        at (fn [] (when (< @pos n) (.charAt s (int @pos))))
        skip (fn [] (while (and (at) (Character/isWhitespace (char (at)))) (vswap! pos inc)))
        operand (fn []
                  (let [text (if (= \' (at))
                               (let [sb (StringBuilder.)]
                                 (vswap! pos inc)
                                 (loop []
                                   (let [c (at)]
                                     (cond
                                       (nil? c) (syntax-error s)
                                       (and (= c \') (= \' (when (< (inc @pos) n) (.charAt s (int (inc @pos))))))
                                       (do (.append sb \') (vswap! pos + 2) (recur))
                                       (= c \') (vswap! pos inc)
                                       :else (do (.append sb c) (vswap! pos inc) (recur)))))
                                 (str sb))
                               (let [start @pos]
                                 (while (and (at) (not (Character/isWhitespace (char (at)))) (not (#{\& \| \! \( \) \< \:} (at))))
                                   (vswap! pos inc))
                                 (subs s start @pos)))
                        _ (when (empty? text) (syntax-error s))
                        [prefix weights] (if (= \: (at))
                                           (do (vswap! pos inc)
                                               (let [start @pos]
                                                 (while (and (at) (#{\* \a \b \c \d \A \B \C \D} (at))) (vswap! pos inc))
                                                 (let [suffix (subs s start @pos)]
                                                   [(str/includes? suffix "*")
                                                    (apply str (distinct (sort (str/upper-case (str/replace suffix "*" "")))))])))
                                           [false ""])]
                    (if normalize
                      (phrase-of (lexemes text) prefix weights)
                      [:lex text prefix weights])))
        expect (fn [c] (skip) (if (= c (at)) (vswap! pos inc) (syntax-error s)))]
    (letfn [(unary []
              (skip)
              (case (at)
                \! (do (vswap! pos inc) (some->> (unary) (vector :not)))
                \( (do (vswap! pos inc) (let [x (or-expr)] (expect \)) x))
                (nil \& \| \) \< \:) (syntax-error s)
                (operand)))
            (phrase-expr []
              (loop [l (unary)]
                (skip)
                (if-let [[op d] (when (= \< (at)) (re-find #"^<(-|\d+)>" (subs s @pos)))]
                  (do (vswap! pos + (count op))
                      (recur (combine [:phrase (if (= "-" d) 1 (parse-long d))] l (unary))))
                  l)))
            (and-expr []
              (loop [l (phrase-expr)]
                (skip)
                (if (= \& (at))
                  (do (vswap! pos inc) (recur (combine [:and] l (phrase-expr))))
                  l)))
            (or-expr []
              (loop [l (and-expr)]
                (skip)
                (if (= \| (at))
                  (do (vswap! pos inc) (recur (combine [:or] l (and-expr))))
                  l)))]
      (skip)
      (if (nil? (at))
        (->TsQuery nil)
        (let [tree (or-expr)]
          (skip)
          (when (at) (syntax-error s))
          (->TsQuery tree))))))

(defn to-tsquery
  [config text]
  (check-config config)
  (parse-tsquery text true))

(defn plainto-tsquery
  [config text]
  (check-config config)
  (->TsQuery (reduce #(combine [:and] %1 [:lex %2 false ""]) nil (lexemes text))))

(defn phraseto-tsquery
  [config text]
  (check-config config)
  (->TsQuery (phrase-of (lexemes text) false "")))

(defn websearch-to-tsquery
  "quoted text is a phrase, -word negates, OR between words is |, other words are ANDed"
  [config text]
  (check-config config)
  (let [terms (re-seq #"(-?)\"([^\"]*)\"?|(\S+)" text)
        [tree]
        (reduce (fn [[acc or?] [_ neg quoted word]]
                  (cond
                    (and word (= "or" (str/lower-case word)) acc) [acc true]
                    :else (let [[negated text] (if word
                                                 (if (and (str/starts-with? word "-") (> (count word) 1)) [true (subs word 1)] [false word])
                                                 [(= "-" neg) quoted])
                                term (phrase-of (lexemes text) false "")
                                term (if (and term negated) [:not term] term)]
                            (if term [(combine (if or? [:or] [:and]) acc term) false] [acc or?]))))
                [nil false]
                terms)]
    (->TsQuery tree)))

;; matching

(defn- positions
  "positions where node matches, for phrase operators"
  [entries [op & args]]
  (case op
    :lex (let [[lexeme prefix] args]
           (if prefix
             (into (sorted-set) (mapcat val) (take-while #(str/starts-with? (key %) lexeme) (subseq entries >= lexeme)))
             (get entries lexeme #{})))
    :phrase (let [[n l r] args
                  ls (positions entries l)]
              (into (sorted-set) (filter #(contains? ls (- % n))) (positions entries r)))
    (:and :or) (let [a (positions entries (first args))
                     b (positions entries (second args))]
                 (if (and (= op :and) (or (empty? a) (empty? b))) #{} (into (sorted-set) (concat a b))))
    :not (err/unsupported "! inside a phrase in tsquery")))

(defn- matches?
  [entries [op & args :as node]]
  (case op
    :lex (let [[lexeme prefix weights] args]
           ;; lexemes from to_tsvector carry the default weight D
           (and (or (empty? weights) (str/includes? weights "D"))
                (if prefix
                  (some-> (first (subseq entries >= lexeme)) key (str/starts-with? lexeme))
                  (contains? entries lexeme))))
    :and (and (matches? entries (first args)) (matches? entries (second args)))
    :or (or (matches? entries (first args)) (matches? entries (second args)))
    :not (not (matches? entries (first args)))
    :phrase (boolean (seq (positions entries node)))))

(defn match
  "tsvector @@ tsquery. an empty query matches nothing"
  [v q]
  (boolean (some->> (:tree q) (matches? (:entries v)))))
