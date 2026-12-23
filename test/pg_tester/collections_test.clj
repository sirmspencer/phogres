(ns pg-tester.collections-test
  "pg-tester's persistent vector and map against java.util collections, over random operations"
  (:require [clojure.test :refer [deftest is testing]])
  (:import [java.util ArrayList HashMap Random]
           [io.github.sirmspencer.phogres PMap PVec]))

(defn- vec-items
  [^PVec v]
  (let [by-index (mapv #(.nth v (int %)) (range (.count v)))]
    (is (= by-index (vec (iterator-seq (.iterator v)))) "iteration matches nth")
    by-index))

(deftest vector-matches-array-list
  (doseq [seed (range 20)]
    (let [rnd (Random. seed)
          expected (ArrayList.)
          ;; old versions must not change when later ones are written
          kept (atom [])]
      (loop [v PVec/EMPTY, step 0]
        (when (< step 3000)
          (let [n (.size expected)
                op (.nextInt rnd 10)
                v (cond
                    (or (zero? n) (< op 6))
                    (do (.add expected step) (.conj v step))

                    (< op 8)
                    (let [i (.nextInt rnd n)] (.set expected i (- step)) (.assocN v (int i) (- step)))

                    :else
                    ;; a batch through a builder
                    (let [b (.asTransient v)
                          k (inc (.nextInt rnd 70))]
                      (dotimes [j k]
                        (if (and (pos? (.size expected)) (.nextBoolean rnd))
                          (let [i (.nextInt rnd (.size expected))]
                            (.set expected i [step j])
                            (.assocN b (int i) [step j]))
                          (do (.add expected [step j]) (.conj b [step j]))))
                      (.persistent b)))]
            (when (zero? (mod step 500)) (swap! kept conj [v (vec expected)]))
            (recur v (inc step)))))
      (testing (str "seed " seed)
        (doseq [[v items] @kept]
          (is (= items (vec-items v))))))))

(deftest builder-is-done-after-persistent
  (let [b (.asTransient PVec/EMPTY)]
    (.persistent b)
    (is (thrown? IllegalStateException (.conj b 1))))
  (let [b (.asTransient PMap/EMPTY)]
    (.persistent b)
    (is (thrown? IllegalStateException (.assoc b 1 1)))))

;; keys with few distinct hashCodes force collision nodes and deep tries
(deftype Colliding [n]
  Object
  (hashCode [_] (int (mod n 7)))
  (equals [_ o] (and (instance? Colliding o) (= n (.-n ^Colliding o))))
  (toString [_] (str "c" n)))

(defn- map-entries
  [^PMap m]
  (let [es (into {} (map (fn [^java.util.Map$Entry e] [(.getKey e) (.getValue e)])) (.entrySet m))]
    (is (= (.count m) (count es)) "iteration visits each key once")
    es))

(deftest map-matches-hash-map
  (doseq [seed (range 20)
          :let [key-fn (if (even? seed) #(str "k" %) ->Colliding)]]
    (let [rnd (Random. seed)
          expected (HashMap.)
          kept (atom [])]
      (loop [m PMap/EMPTY, step 0]
        (when (< step 4000)
          (let [k (key-fn (.nextInt rnd 600))
                op (.nextInt rnd 10)
                m (cond
                    (< op 5) (do (.put expected k step) (.assoc m k step))
                    (< op 8) (do (.remove expected k) (.without m k))
                    :else
                    (let [b (.asTransient m)]
                      (dotimes [j (inc (.nextInt rnd 50))]
                        (let [k (key-fn (.nextInt rnd 600))]
                          (if (.nextBoolean rnd)
                            (do (.put expected k [step j]) (.assoc b k [step j]))
                            (do (.remove expected k) (.without b k)))))
                      (.persistent b)))]
            (is (= (.size expected) (.count m)))
            (is (= (.get expected k) (.valAt m k)))
            (when (zero? (mod step 400)) (swap! kept conj [m (into {} expected)]))
            (recur m (inc step)))))
      (testing (str "seed " seed)
        (doseq [[^PMap m snapshot] @kept]
          (is (= snapshot (map-entries m)))
          (is (= (java.util.HashMap. ^java.util.Map snapshot) m) "equals a java map with the same entries")
          (is (= (.hashCode (java.util.HashMap. ^java.util.Map snapshot)) (.hashCode m)))
          (doseq [[k v] snapshot] (is (= v (.valAt m k))))
          (is (not (.containsKey m (key-fn 100000)))))))))

(deftest map-basics
  (let [m (-> PMap/EMPTY (.assoc "a" 1) (.assoc "b" nil))]
    (is (.containsKey m "b") "a key mapped to null is present")
    (is (not (.containsKey m "c")))
    (is (identical? m (.assoc m "a" 1)) "assoc of the same value returns the same map")
    (is (identical? m (.without m "zz")) "without a missing key returns the same map")
    (is (= 0 (.count (-> m (.without "a") (.without "b")))))
    (is (thrown? UnsupportedOperationException (.put m "x" 1)))
    (is (thrown? IllegalArgumentException (.assoc m nil 1)))))

(deftest vector-grows-deep
  ;; past 32^3 elements the trie is four levels deep
  (let [n 40000
        by-conj (reduce (fn [^PVec v i] (.conj v i)) PVec/EMPTY (range n))
        by-builder (.persistent ^io.github.sirmspencer.phogres.PVec$Builder (reduce (fn [^io.github.sirmspencer.phogres.PVec$Builder b i] (.conj b i)) (.asTransient PVec/EMPTY) (range n)))
        changed (reduce (fn [^PVec v i] (.assocN v (int i) (- i))) by-builder (range 0 n 997))]
    (is (= (range n) (vec-items by-conj)))
    (is (= (range n) (vec-items by-builder)))
    (is (= (map #(if (zero? (mod % 997)) (- %) %) (range n)) (vec-items changed)))
    (is (= (range n) (vec-items by-builder)) "the original is unchanged")))
