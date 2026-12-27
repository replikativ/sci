(ns sci.managed-owner-lifetime-test
  "Values of dropped atoms, delays, promises, multimethods and mutable instances
   are released while the interpreter stays open, without a fork."
  (:require [clojure.test :refer [deftest is testing]]
            [sci.core :as sci]
            [sci.impl.world])
  (:import [java.lang.ref WeakReference]))

(defn- context []
  (let [payloads (atom {})]
    {:payloads payloads
     :ctx (sci/init {:runtime-mode :forkable
                     :bindings {'payload (fn [k]
                                           (let [value (Object.)]
                                             (swap! payloads assoc k (WeakReference. value))
                                             value))}})}))

(defn- alive? [payloads k]
  (some? (.get ^WeakReference (get @payloads k))))

(defn- released?
  "Whether `k` is collected within some seconds of evaluations in `ctx`."
  [ctx payloads k]
  (loop [n 0]
    (cond (not (alive? payloads k)) true
          (= 100 n) false
          :else (do (System/gc)
                    (Thread/sleep 10)
                    (sci/eval-string* ctx "nil")
                    (recur (inc n))))))

(defn- descriptors [ctx]
  (count (:managed-descriptors @(.-registry ^sci.impl.world.DenseWorld (:sci.impl/world ctx)))))

(deftest dropped-owners-release-their-values-without-a-fork
  (doseq [[kind form] {:atom "(atom (payload :x))"
                       :atom-meta "(atom 1 :meta {:p (payload :x)})"
                       :delay "(doto (delay (payload :x)) deref)"
                       :promise "(doto (promise) (deliver (payload :x)))"
                       :multimethod "(let [p (payload :x)] (defmulti m identity) (defmethod m 1 [_] p) m)"
                       :mutable "(do (deftype T [^:volatile-mutable a]) (->T (payload :x)))"}]
    (testing kind
      (let [{:keys [ctx payloads]} (context)]
        (sci/eval-string* ctx (str "(def a " form ") nil"))
        (sci/eval-string* ctx "(def kept (atom (payload :kept))) nil")
        (dotimes [_ 5] (System/gc) (sci/eval-string* ctx "nil"))
        (is (alive? payloads :x))
        (sci/eval-string* ctx "(def a nil) (def m nil)")
        (is (released? ctx payloads :x))
        (is (alive? payloads :kept))
        (is (true? (sci/eval-string* ctx "(some? @kept)")))))))

(deftest the-host-need-not-wait-for-the-jvm-to-queue-what-it-collected
  (let [{:keys [ctx payloads]} (context)]
    (sci/eval-string* ctx "(def a (atom (payload :x))) (def a nil)")
    ;; As right after a collection: cleared, and not queued yet.
    (doseq [{:keys [owner-ref]} (vals (:managed-descriptors @(.-registry ^sci.impl.world.DenseWorld (:sci.impl/world ctx))))]
      (.clear ^WeakReference owner-ref))
    (sci/release-dropped! ctx)
    (is (zero? (descriptors ctx)))
    (System/gc)
    (is (not (alive? payloads :x)))))

(deftest nothing-is-kept-of-collected-lazy-values
  (let [{:keys [ctx]} (context)
        ^sci.impl.world.DenseWorld world (:sci.impl/world ctx)
        ;; reachable from nothing but the world
        index (fn [] (WeakReference. @@(.-lazy-caches world)))]
    (sci/eval-string* ctx "(def kept (map inc (range 100))) (first kept)
                           (dotimes [i 20000] (first (map inc [i])))")
    (let [^WeakReference before (index)]
      (System/gc)
      (sci/release-dropped! ctx)
      (System/gc)
      (is (nil? (.get before)) "the entries of 20,000, and the table that had room for them")
      (is (> 100 (.size ^java.util.Map (.get ^WeakReference (index))))))
    (testing "and what is alive still forks"
      (let [child (sci/fork ctx)]
        (is (= 5050 (sci/eval-string* child "(reduce + kept)") (sci/eval-string* ctx "(reduce + kept)")))))))

(deftest a-fork-keeps-what-it-still-uses
  (let [{:keys [ctx payloads]} (context)]
    (sci/eval-string* ctx "(def a (atom (payload :x))) nil")
    (let [child (sci/fork ctx)]
      (sci/eval-string* ctx "(def a nil)")
      (dotimes [_ 10] (System/gc) (Thread/sleep 5) (sci/eval-string* ctx "nil"))
      (is (alive? payloads :x))
      (is (true? (sci/eval-string* child "(some? @a)")))
      (testing "and all worlds release it, wherever the evaluation runs"
        (sci/eval-string* child "(def a nil)")
        (is (released? ctx payloads :x)))
      (is (= 3 (sci/eval-string* child "@(atom 3)"))))))

(deftest one-evaluation-that-makes-many-atoms-stays-bounded
  (let [{:keys [ctx]} (context)
        most (volatile! 0)]
    (sci/call-with-context
     ctx
     (fn []
       (let [make (sci/eval-string* ctx "(fn [] (dotimes [_ 1000] (atom (long-array 100))))")]
         (sci/eval-string* ctx "nil")
         (dotimes [_ 50]
           (make)
           (System/gc)
           (Thread/sleep 5)
           (vswap! most max (descriptors ctx))))))
    (is (< @most 25000) "of 50000")))

(deftest forks-racing-with-reclaims-lose-nothing-and-keep-nothing
  (let [{:keys [ctx payloads]} (context)
        stop (atom false)
        _ (sci/eval-string* ctx "(def live (mapv atom (range 200))) (def a nil)")
        collector (future (while (not @stop)
                            (System/gc)
                            (Thread/sleep 50) ; let the others run
                            (sci/release-dropped! ctx)))
        writer (future (dotimes [n 300]
                         (sci/eval-string* ctx (str "(def a (mapv (fn [_] (atom (payload " n "))) (range 20))) nil")))
                       (sci/eval-string* ctx "(def a nil)"))
        children (doall (for [_ (range 150)]
                          (let [child (sci/fork ctx)]
                            (is (= (range 200) (sci/eval-string* child "(map deref live)")))
                            (is (true? (sci/eval-string* child "(every? (comp some? deref) a)")))
                            (sci/eval-string* child "(def a nil)")
                            child)))]
    @writer
    (reset! stop true)
    @collector
    (is (every? #(released? ctx payloads %) (range 300)))
    (is (= 150 (count children)))
    (is (= (range 200) (sci/eval-string* (last children) "(map deref live)")))))
