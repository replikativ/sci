(ns sci.fork
  "Host cooperation for forkable SCI runtime values.")

(defprotocol Forkable
  "Values with an application-defined realization in a forked SCI world.

  `fork-value` is called at most once for each identical value during one
  fork. Return an independent realization to isolate it, return `this` to
  share an external resource deliberately, or throw to prohibit the fork."
  (fork-value [this]
    "Return this value's realization in the child world."))

;; A forked world never waits for, re-runs or shares a task still running in
;; its parent. The copy section records which world-held trusted Futures were
;; done when it read them (`*done-at-cut*`, an IdentityHashMap); without it
;; their current state is used. Each Future is read at its own moment during
;; the copy: task completion is not a SCI write, so related Futures are not
;; part of one consistent cut.
(def ^:no-doc ^:dynamic *done-at-cut* nil)

#?(:clj
   (defn- exact-trusted-future-class? [^Class c]
     (or (identical? c java.util.concurrent.FutureTask)
         (identical? c java.util.concurrent.CompletableFuture))))

#?(:clj
   (def ^:private future-call-delegate-fields
     ;; the future-call wrapper class -> its captured `fut` field (or ::none)
     (java.util.concurrent.ConcurrentHashMap.)))

#?(:clj
   (defn- future-call-delegate
     "The Future a clojure.core/future wrapper delegates to, read from its
      captured field (no method of it is called), or nil."
     [value]
     (let [c (class value)
           field (or (.get ^java.util.concurrent.ConcurrentHashMap future-call-delegate-fields c)
                     (let [f (try (doto (.getDeclaredField ^Class c "fut")
                                    (.setAccessible true))
                                  (catch Exception _ ::none))]
                       (.put ^java.util.concurrent.ConcurrentHashMap future-call-delegate-fields c f)
                       f))]
       (when (instance? java.lang.reflect.Field field)
         (.get ^java.lang.reflect.Field field value)))))

#?(:clj
   (defn ^:no-doc trusted-future?
     "Futures whose isDone is a plain volatile read, safe to call while the
      copy section excludes every writer: exactly FutureTask and
      CompletableFuture (subclasses may override isDone), and a
      clojure.core/future wrapper whose delegate (what the send-off
      executor's submit returned) is exactly one of those. Any other Future's
      isDone is host code and is never called by a fork."
     [value]
     (let [c (class value)]
       (or (exact-trusted-future-class? c)
           (and (.startsWith (.getName ^Class c) "clojure.core$future_call$reify")
                (let [delegate (future-call-delegate value)]
                  (and (some? delegate)
                       (exact-trusted-future-class? (class delegate)))))))))

#?(:clj
   (defn- forked-future-error []
     (ex-info "This future was still running when its SCI world was forked; its result exists only in the parent world."
              {:type :sci/forked-future})))

#?(:cljd nil
   :clj
   (deftype ForkedFuture []
     ;; The child's realization of a Future still pending or running at the
     ;; cut: completed, not cancelled, and deref throws ex-data
     ;; {:type :sci/forked-future}.
     Forkable
     (fork-value [this] this)
     java.util.concurrent.Future
     (get [_] (throw (forked-future-error)))
     (get [_ _ _] (throw (forked-future-error)))
     (isDone [_] true)
     (isCancelled [_] false)
     (cancel [_ _] false)
     clojure.lang.IDeref
     (deref [_] (throw (forked-future-error)))
     clojure.lang.IBlockingDeref
     (deref [_ _ _] (throw (forked-future-error)))
     clojure.lang.IPending
     (isRealized [_] true)))

#?(:clj
   (defn- fork-future
     "A trusted Future done when the copy read it is shared: its value,
      failure or cancellation can no longer change. Any other Future (pending,
      or of an untrusted class) forks as a `ForkedFuture`; the parent's task
      keeps running and is never waited for, re-run or asked anything."
     [^java.util.concurrent.Future value]
     (if (and (trusted-future? value)
              (if-let [^java.util.IdentityHashMap done *done-at-cut*]
                (.containsKey done value)
                (.isDone value)))
       value
       (ForkedFuture.))))

(defn- transient-value? [value]
  #?(:clj (instance? clojure.lang.ITransientCollection value)
     :cljs (satisfies? ITransientCollection value)
     :cljd (satisfies? ITransientCollection value)))

(defn- unmanaged-mutable-value? [value]
  #?(:clj (or (instance? clojure.lang.Atom value)
              (instance? clojure.lang.Ref value)
              (instance? clojure.lang.Agent value)
              (instance? clojure.lang.Volatile value)
              (instance? clojure.lang.MultiFn value))
     :cljs (or (instance? cljs.core/Atom value)
               (instance? cljs.core/Volatile value)
               (instance? cljs.core/MultiFn value))
     ;; Portable concrete runtime types for these hosts still need auditing.
     :cljd false))

(defn ^:no-doc affine-resource-kind [value]
  #?(:clj
     (cond
       (instance? clojure.lang.LazySeq value) :lazy-seq
       (instance? clojure.lang.Iterate value) :iterate
       (instance? clojure.lang.Cycle value) :cycle
       (instance? clojure.lang.IteratorSeq value) :iterator-seq
       (instance? clojure.lang.EnumerationSeq value) :enumeration-seq
       (instance? clojure.lang.Delay value)
       (when-not (realized? value) :pending-delay)
       (instance? java.io.Closeable value) :closeable
       (instance? java.lang.AutoCloseable value) :auto-closeable
       (instance? java.util.Iterator value) :iterator
       (instance? java.util.Enumeration value) :enumeration
       (instance? java.util.Spliterator value) :spliterator
       (instance? java.util.regex.Matcher value) :regex-matcher
       (instance? java.util.Random value) :random-generator
       (instance? java.nio.Buffer value) :buffer
       (instance? java.lang.Thread value) :thread
       (instance? java.lang.ThreadLocal value) :thread-local
       (instance? java.lang.Process value) :process
       (instance? java.util.concurrent.Executor value) :executor
       (instance? java.util.concurrent.locks.Lock value) :lock
       (instance? java.util.concurrent.CountDownLatch value) :count-down-latch
       (instance? java.util.concurrent.Semaphore value) :semaphore
       (instance? java.util.concurrent.Phaser value) :phaser
       (instance? java.util.concurrent.CyclicBarrier value) :cyclic-barrier
       (instance? java.lang.StringBuilder value) :string-builder
       (instance? java.lang.StringBuffer value) :string-buffer
       (instance? java.util.BitSet value) :bit-set
       (instance? java.util.Date value) :date
       (instance? java.util.Calendar value) :calendar
       (instance? java.util.concurrent.atomic.AtomicReference value) :atomic-reference
       (instance? java.util.concurrent.atomic.AtomicBoolean value) :atomic-boolean
       (instance? java.util.concurrent.atomic.AtomicInteger value) :atomic-integer
       (instance? java.util.concurrent.atomic.AtomicLong value) :atomic-long
       (instance? java.util.concurrent.atomic.AtomicReferenceArray value) :atomic-reference-array
       (instance? java.util.concurrent.atomic.AtomicIntegerArray value) :atomic-integer-array
       (instance? java.util.concurrent.atomic.AtomicLongArray value) :atomic-long-array
       (instance? java.util.concurrent.atomic.AtomicMarkableReference value) :atomic-markable-reference
       (instance? java.util.concurrent.atomic.AtomicStampedReference value) :atomic-stamped-reference
       (instance? java.util.concurrent.atomic.LongAdder value) :long-adder
       (instance? java.util.concurrent.atomic.DoubleAdder value) :double-adder
       (and (instance? java.util.Map value)
            (not (instance? clojure.lang.IPersistentCollection value)))
       :java-map
       (and (instance? java.util.Collection value)
            (not (instance? clojure.lang.IPersistentCollection value)))
       :java-collection
       :else nil)
     :cljs
     (cond
       (instance? cljs.core/LazySeq value) :lazy-seq
       (instance? cljs.core/Iterate value) :iterate
       (instance? cljs.core/Cycle value) :cycle
       (instance? cljs.core/ES6IteratorSeq value) :iterator-seq
       (instance? cljs.core/Delay value)
       (when-not (realized? value) :pending-delay)
       (instance? js/Promise value) :promise
       (instance? js/Date value) :date
       (instance? js/Map value) :map
       (instance? js/Set value) :set
       (instance? js/WeakMap value) :weak-map
       (instance? js/WeakSet value) :weak-set
       (instance? js/RegExp value) :regexp
       (instance? js/ArrayBuffer value) :array-buffer
       :else nil)
     :cljd nil))

(defn- default-fork-value [value]
  (let [affine-kind (affine-resource-kind value)]
    (cond
      #?@(:clj [(instance? java.util.concurrent.Future value)
                (fork-future value)])

      (transient-value? value)
      (throw (ex-info
              "Cannot fork a SCI world containing an affine transient collection. Provide :fork-fn to define an explicit policy."
              {:type ::affine-resource
               :resource value}))

      (unmanaged-mutable-value? value)
      (throw (ex-info
              "Cannot fork a SCI world containing an unmanaged mutable host value. Implement Forkable or provide :fork-fn to define an explicit policy."
              {:type ::unmanaged-mutable-value
               :resource value}))

      affine-kind
      (throw (ex-info
              (str "Cannot fork a SCI world containing an affine or external host resource (" (name affine-kind) "). Implement Forkable or provide :fork-fn to define an explicit policy.")
              {:type ::affine-resource
               :resource-kind affine-kind
               ;; Error reporting must not realize a rejected lazy stream or
               ;; consume an iterator just to print its exception data.
               :resource-type #?(:cljd "opaque-host-resource"
                                  :default (str (type value)))}))

      #?(:clj (and (some? value) (.isArray ^Class (class value)))
         :cljs (array? value)
         :cljd false)
      #?(:clj (aclone value)
         :cljs (.slice value)
         :cljd value)

      :else value)))

#?(:clj
   (def ^:private plain-classes
     ;; the exact classes default-fork-value returns as they are; a subclass
     ;; or another class of the same interfaces (Iterate, Cycle, a proxy) may
     ;; be affine and is decided by default-fork-value
     (java.util.HashSet.
      ^java.util.Collection
      (vector String clojure.lang.Keyword clojure.lang.Symbol Long Double Integer
                         Boolean clojure.lang.Ratio java.math.BigInteger java.math.BigDecimal
                         clojure.lang.BigInt Character java.util.UUID java.util.regex.Pattern
                         clojure.lang.PersistentArrayMap clojure.lang.PersistentHashMap
                         clojure.lang.PersistentTreeMap clojure.lang.PersistentVector
                         clojure.lang.PersistentHashSet clojure.lang.PersistentTreeSet
                         clojure.lang.PersistentList clojure.lang.PersistentList$EmptyList
                         clojure.lang.MapEntry clojure.lang.PersistentQueue))))

#?(:clj
   (def ^:private ^java.lang.ClassValue compiled-fn-class
     ;; a class shaped as Clojure's compiler emits an fn: final, directly
     ;; extending AFunction or RestFn (no proxy, gen-class, reify or deftype
     ;; can be), and implementing no interface but IFn's primitive ones. A
     ;; class written in another language of that shape and implementing
     ;; Forkable, Future, Closeable, Iterator, … fails the last test; the
     ;; affine checks name either interfaces or classes that cannot
     ;; directly extend AFunction.
     (proxy [java.lang.ClassValue] []
       (computeValue [^Class c]
         (boolean (and (java.lang.reflect.Modifier/isFinal (.getModifiers c))
                       (let [super (.getSuperclass c)]
                         (or (identical? super clojure.lang.AFunction)
                             (identical? super clojure.lang.RestFn)))
                       (every? #(.startsWith (.getName ^Class %) "clojure.lang.IFn$")
                               (.getInterfaces c))))))))

#?(:clj
   (defn- plain-value?
     "A value `default-fork-value` returns unchanged, decided by its exact class."
     [value]
     (or (nil? value)
         (let [c (class value)]
           (or (.contains ^java.util.Set plain-classes c)
               (.get compiled-fn-class c))))))

#?(:clj
   (defn- memoized-forker [fallback]
     (let [memo (java.util.IdentityHashMap.)
           ;; Direct protocol implementations cover the normal deftype and
           ;; defrecord cases without paying satisfies?'s extension lookup for
           ;; every Var root. Preserve extend-type support when it is in use.
           extended? (boolean (seq (extenders Forkable)))]
       (fn [value]
         (cond
           ;; values default-fork-value returns as they are; only a host
           ;; fallback or an extension of Forkable could claim them
           (and (nil? fallback) (not extended?) (plain-value? value))
           value

           (.containsKey memo value)
           (.get memo value)

           :else
           (let [forked
                 (if (or (instance? sci.fork.Forkable value)
                         (and extended? (satisfies? Forkable value)))
                   (fork-value value)
                   (if fallback
                     (fallback value)
                     (default-fork-value value)))]
             (.put memo value forked)
             forked)))))
   :cljs
   (defn- memoized-forker [fallback]
     (let [memo (js/Map.)]
       (fn [value]
         (if (.has memo value)
           (.get memo value)
           (let [forked (if (satisfies? Forkable value)
                          (fork-value value)
                          (if fallback
                            (fallback value)
                            (default-fork-value value)))]
             (.set memo value forked)
             forked)))))
   :cljd
   (defn- memoized-forker [fallback]
     ;; ClojureDart has no portable identity-map abstraction. Forkable host
     ;; resources are expected to be few, so keep a small identity alist.
     (let [memo (volatile! [])
           missing (Object.)]
       (fn [value]
         (let [cached (reduce (fn [_ [source forked]]
                                (if (identical? source value)
                                  (reduced forked)
                                  missing))
                              missing
                              @memo)]
           (if (identical? missing cached)
             (let [forked (if (satisfies? Forkable value)
                            (fork-value value)
                            (if fallback
                              (fallback value)
                              (default-fork-value value)))]
               (vswap! memo conj [value forked])
               forked)
             cached))))))

(defn ^:no-doc value-forker
  "Create the value transformer for one SCI fork."
  [fallback]
  (memoized-forker fallback))
