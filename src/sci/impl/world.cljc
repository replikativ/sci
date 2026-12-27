(ns sci.impl.world
  "Dense, fork-local runtime state for SCI contexts.

  Stable handles are assigned integer slots once per context lineage. A world
  stores slot values densely; a fork copies that array. Mutable primitives CAS
  only their own slot, so unrelated atoms never contend on a shared world root.

  Locking (JVM). Evaluation takes no world lock and reads slots lock-free.
  - `slot-gate` (read): every slot write, together with the host-object
    mirror of a primary world (Var root/meta, Namespace meta, Type data,
    volatile) and a lazy realization step. No user code runs inside.
  - `publish-gate` (read): a publication of several slot writes that must
    appear together, e.g. a def's value and metadata. No user code runs
    inside: Var watch notifications are deferred until it ends, and the
    namespace-environment atom (whose watches and validator are user code)
    is never updated inside.
  - A fork takes both write locks only for the copy: primary realization, the
    cells, the lazy realization caches and the namespace environment. It
    excludes writers for that copy and never waits for an evaluation.
  - A resize takes `slot-gate` exclusively for the array copy.
  A fork is therefore a cut between individual publications. Every
  publication makes its result reachable last: slots are written before an
  environment mapping or slot value refers to the handle.

  Copy-section audit (JVM). Everything that runs while a fork holds the
  source's `publish-gate` and `slot-gate` write locks follows one rule: no
  user (interpreted) code, and it waits only on leaf locks, which are never
  held while waiting for another lock or for user code. The participants:
  - Primary snapshot (`realize-primary!`): reads Var roots and metadata,
    namespace metadata, Type data and SCI volatile/ref roots through `fork`'s
    snapshot fns; plain field reads.
  - Stock cache hooks (`IForkableWorldCache` of SCI's lazy caches): copy an
    existing realization in short map sections; they never realize a lazy
    value or take its realization monitor. The owner index is a WeakHashMap
    under its own monitor (leaf); owners hash by identity.
  - Trusted-Future check (`sci.fork/trusted-future?`): `isDone` only on exact
    FutureTask / CompletableFuture or a `clojure.core/future` wrapper around
    one (a volatile read); the wrapper's delegate is read reflectively, its
    Field cached in a ConcurrentHashMap (leaf bin locks, class reflection).
  - SCI's own copiers (`copy-cells!`), installed only by SCI and the host
    (`install-var-fork-fns!`), never from Var metadata or any evaluation:
    `fork-loaded-libs` (operand: the built-in `*loaded-libs*` root, a ref /
    atom only SCI's `add-loaded-lib` updates with `conj`; the JVM deref may
    wait for that commit's ref lock), the CLJS `fork-type-data` (operand: the
    type's JS prototype, which only SCI sets: interpreted `alter-meta!` and
    `-create-type` cannot replace it) and the ClojureDart method table
    (`identity`). Var copiers installed through `:fork-fns` are host code
    with the same rule.
  - The namespace environment snapshot: a deref of the env atom.
  - The fork plan (`fork-plan`): computed before the copy section; only a
    registry change racing the fork recomputes it inside: pure allocation
    and identity hashing of the registry's handles.
  - Retirement (`retire-world!`) is not inside a copy: it takes the slot
    read lock, so it waits for a copy in progress (and a copy for it); its
    cache hooks (`IWorldCache`) only drop private entries.
  - Failed-copy cleanup retires the unpublished target after the source's
    locks are released.
  - Host `IForkableWorldCache` / `IWorldCache` implementations are trusted
    host code under the same rule.
  - The index of the lineage's worlds (`reclaimer`), in which a copy enters its
    target before it reads a cell: a WeakHashMap under its own monitor (leaf).
  The locks are blocking and non-fair: waiting under them is acyclic, but
  has no time bound. A fork's copy waits for in-flight slot writes and
  publications (which run no user code), and they wait for the copy."
  (:require [sci.ctx-store :as store]
            [sci.fork :as fork]
            [sci.impl.execution :as execution])
  #?@(:cljd []
      :clj [(:import [java.lang.ref ReferenceQueue WeakReference]
                     [java.util IdentityHashMap WeakHashMap]
                     [java.util.concurrent.atomic AtomicReferenceArray]
                     [java.util.concurrent.locks ReentrantReadWriteLock])]))

(def absent #?(:cljd (Object.) :clj (Object.) :cljs (js/Object.)))

;; `gate` is retained for embedders that read the field; SCI no longer locks
;; it, so a read permit taken there never delays a fork or a retirement.
;; `retirement` is nil while open, else an atom of
;; {:retained {owner realization} :done? bool}.
;; `in-flight` counts evaluations and host accesses inside the world; a
;; retired world is cleared (cells, retained caches) when it drops to zero.
#?(:clj
   (defmacro ^:private reachability-fence [owner]
     (if (some #(= "reachabilityFence" (.getName ^java.lang.reflect.Method %))
               (.getMethods java.lang.ref.Reference))
       `(java.lang.ref.Reference/reachabilityFence ~owner)
       `(locking ~owner nil)))) ; Java 8

(defn keeping
  "`result`. While that argument is computed, `owner` waits for this call and so
   counts as reachable. An operation on managed slots needs it: once the JVM no
   longer sees the owner used, it may collect it although the operation is still
   running, and `reclaim!` would clear its slots."
  [owner result]
  #?(:clj (reachability-fence owner))
  result)

(defn- new-reclaimer
  "What `reclaim!` shares in a lineage: the queue of collected owners, a weak
   index of the worlds, the managed index at its last run, and whether that run
   has to be repeated."
  []
  #?(:clj {:queue (ReferenceQueue.) :worlds (WeakHashMap.) :last (atom 0) :pending (atom false)}
     :default nil))

(defn- reclaimer [registry] (:reclaimer @registry))

(deftype DenseWorld [cells-holder registry gate slot-gate publish-gate
                     persistent? open? retirement in-flight lazy-caches
                     fork-plan])

(defprotocol IForkableWorldCache
  (-fork-world-cache! [owner source target]
    "Copy an existing source realization into the unpublished target without
     invoking deferred computation. Missing source state remains missing.
     Called inside the fork's copy section: it must not block or run user
     code."))

(defprotocol IWorldCache
  (-retire-world-cache! [owner world]
    "Release this managed owner's cache for one retired world.
     This internal hook only removes private cache entries: no user callbacks
     or I/O. It must be idempotent so failed retirement can be retried."))

(defprotocol IRetainedWorldCache
  (-world-cache-entry [owner world]
    "This owner's realization for `world`, or nil. Retirement keeps it in the
     retired world itself, so evaluations still running there find it after
     the owner released it."))

(def ^:private retirement-refusal
  "Marks the engine's own refusals of a retired world (`retired-error?`): an
   application cannot construct an exception carrying this object."
  #?(:cljd (Object.) :clj (Object.) :cljs (js/Object.)))

(defn retired-refusal
  "The engine's refusal of an access to a retired world."
  []
  (ex-info "SCI world has been retired."
           {:type ::retired-world ::refusal retirement-refusal}))

(defn assert-open! [^DenseWorld world]
  (when-not @(.-open? world)
    (throw (retired-refusal)))
  world)
(deftype ReadWorld [world primary?])

(defprotocol IWorldTracked
  (-world-tracked? [handle])
  (-world-home-ctx [handle])
  (-mark-world-tracked! [handle home-ctx]))

(defprotocol IBuiltIn
  "Trusted provenance of `:sci/built-in` on a SCI Var or namespace. The flag,
   not the object's stored metadata, decides write protection, a Var's
   home, whether forks process its value (`host-fork?`) and `:allow`'s
   implicit permission of non-built-in Vars; metadata reads report it.
   - Set at construction by the host constructors `sci.core/new-var`,
     `new-dynamic-var`, `new-macro-var` and `create-ns` (and SCI's own
     tables) from their construction metadata.
   - Afterwards by trusted metadata writes (`sci.impl.vars/meta-write-source`):
     host code may set or clear it (JVM `alter-meta!` with no SCI context bound,
     `sci/alter-var-meta!`, `sci/reset-var-meta!`; clearing still passes the
     write check); an `:unrestricted` evaluation may only set it.
   - Interpreted metadata (`def`, `defonce`, `intern`, `ns`, `alter-meta!`,
     `reset-meta!`) can neither set nor clear it, and interop cannot reach
     `-set-built-in!` (`sci.impl.reflector/internal-class?`).
   The flag belongs to the object: it holds for every world and lineage
   holding it, also a fork whose stored metadata predates it."
  (-built-in? [x])
  (-set-built-in! [x built-in?]))

(defprotocol ITypeData
  "A SCI Type's data under forks (`type-data-of`); implemented by
   `sci.lang.Type`, which owns the host field."
  (-data-for [t]
    "The type's definition as its instances' methods see it
     (`type-data-of` with `instance-call?`).")
  (-own-data [t clone]
    "The active world's own realization of the data, else `(clone host-field)`:
     the base of a (re)definition in that world. Writes nothing.")
  (-own-data! [t clone]
    "The active world's own realization, first copied (copy-on-write, through
     `clone`) from the authoritative data when that world has none."))

(defn retired-error?
  "Whether `e`, or an exception it wraps (SCI wraps errors raised in
   interpreted code with their location), is the engine's own refusal of a
   retired world: identified by a private marker, never by the public
   `:type` an application exception may also carry."
  [e]
  (loop [e e]
    (cond (nil? e) false
          (identical? retirement-refusal (::refusal (ex-data e))) true
          :else (recur (ex-cause e)))))

(defn read-world [world primary?]
  (ReadWorld. world primary?))

(defn- new-cells [n]
  #?(:cljd
     (#/(List/filled dynamic) n absent)
     :clj
     (let [a (AtomicReferenceArray. (int n))]
       (dotimes [i n] (.set a i absent))
       a)
     :cljs
     (let [a (object-array n)]
       (dotimes [i n] (aset a i absent))
       a)))

(defn- cells-length [cells]
  #?(:cljd (.-length ^List cells)
     :clj (.length ^AtomicReferenceArray cells)
     :cljs (alength cells)))

(defn- cells-get [cells slot]
  #?(:cljd (aget ^List cells slot)
     :clj (.get ^AtomicReferenceArray cells (int slot))
     :cljs (aget cells slot)))

(defn- cells-set! [cells slot value]
  #?(:cljd (aset ^List cells slot value)
     :clj (.set ^AtomicReferenceArray cells (int slot) value)
     :cljs (aset cells slot value))
  value)

(defn- cells-cas! [cells slot old new]
  #?(:cljd
     (if (identical? old (cells-get cells slot))
       (do (cells-set! cells slot new) true)
       false)
     :clj (.compareAndSet ^AtomicReferenceArray cells (int slot) old new)
     :cljs
     (if (identical? old (cells-get cells slot))
       (do (cells-set! cells slot new) true)
       false)))

(defn- copy-of-cells
  "A new array of `n` cells: the first `logical-n` slots of `source` (absent
   past its end), absent after them. Only inside a copy section, which
   excludes every writer of `source`, and before the result is published:
   so the JVM fills a plain array, and the array's final field publishes
   its contents with it."
  [source n logical-n]
  #?(:clj
     (let [^AtomicReferenceArray source source
           n (int n)
           available (min (int logical-n) (.length source))
           a (object-array n)]
       (dotimes [i available] (aset a i (.get source i)))
       (java.util.Arrays/fill a (int available) n absent)
       (AtomicReferenceArray. a))
     :default
     (let [target (new-cells n)]
       (dotimes [i logical-n]
         (cells-set! target i (if (< i (cells-length source)) (cells-get source i) absent)))
       target)))

(defn- current-cells [^DenseWorld world]
  @(.-cells-holder world))

(defn- with-cells-read-lock
  "A slot write section: excluded by a resize or a fork's copy. `f` must not
   run user code or wait on anything but these locks."
  [^DenseWorld world f]
  #?(:cljd (f)
     :clj (let [lock (.readLock ^ReentrantReadWriteLock (.-slot-gate world))]
            (.lock lock)
            (try (f) (finally (.unlock lock))))
     :cljs (f)))

(declare selected-world)

(defn with-selected-slot-section
  "Run `f` (no user code) as one slot write of the selected world, so a fork's
   copy sees it entirely or not at all. Used for lazy realization steps."
  [f]
  (if-let [world (selected-world)]
    (with-cells-read-lock world f)
    (f)))

(defn- with-cells-write-lock [^DenseWorld world f]
  #?(:cljd (f)
     :clj (let [lock (.writeLock ^ReentrantReadWriteLock (.-slot-gate world))]
            (.lock lock)
            (try (f) (finally (.unlock lock))))
     :cljs (f)))

;; Callbacks (Var watches) reached inside a publication run after it ends.
;; JVM: per thread [depth deferred-thunks]; elsewhere one state.
#?(:cljd (def ^:private publication-state (volatile! (into-array [0 nil])))
   :clj
   (def ^:private ^ThreadLocal publication-state
     (ThreadLocal/withInitial
      (reify java.util.function.Supplier
        (get [_] (object-array [0 nil])))))
   :default
   (def ^:private publication-state (volatile! (object-array [0 nil]))))

(defn- current-publication-state []
  #?(:clj (.get ^ThreadLocal publication-state)
     :default @publication-state))

(defn run-after-publication!
  "Run `thunk` now, or after the publication this thread is inside ends.
   Used for user callbacks (watches) triggered by a published write."
  [thunk]
  (let [#?(:cljd ^List state :default ^objects state) (current-publication-state)]
    (if (pos? (long (aget state 0)))
      (aset state 1 (conj (or (aget state 1) []) thunk))
      (thunk))
    nil))

(defn- run-deferred! [#?(:cljd ^List state :default ^objects state)]
  (let [thunks (aget state 1)]
    (aset state 1 nil)
    (reduce (fn [error thunk]
              (try (thunk) error
                   (catch #?(:clj Throwable :cljs :default :cljd Object) e
                     (or error e))))
            nil thunks)))

(defn publishing-in
  "Run `f` as one publication in `world`: a fork's copy observes all of its
   writes or none. `f` must not run user code; callbacks it triggers through
   `run-after-publication!` run after the publication, in order."
  [#?(:cljd ^DenseWorld? world :default ^DenseWorld world) f]
  (if (nil? world)
    (f)
    (let [#?(:cljd ^List state :default ^objects state) (current-publication-state)
          depth (aget state 0)
          run #(do (aset state 0 #?(:clj (num (inc (long depth)))
                                    :default (inc depth)))
                   (try (f) (finally (aset state 0 depth))))
          [ok result]
          (try
            [true #?(:clj (let [lock (.readLock ^ReentrantReadWriteLock (.-publish-gate world))]
                            (.lock lock)
                            (try (run) (finally (.unlock lock))))
                     :default (run))]
            (catch #?(:clj Throwable :cljs :default :cljd Object) e [false e]))
          deferred-error (when (zero? (long depth)) (run-deferred! state))]
      (cond (not ok) (throw result)
            deferred-error (throw deferred-error)
            :else result))))

;; Writers of one handle's slot pair (a def's value and metadata) are
;; serialized by a striped monitor, so two definitions never interleave into
;; one's value with the other's metadata. `f` runs no user code and takes no
;; other monitor that may be held across user code.
#?(:clj
   (def ^:private handle-locks
     (let [a (object-array 64)]
       (dotimes [i 64] (aset a i (Object.)))
       a)))

(defn with-handle-lock [handle f]
  #?(:clj (locking (aget ^objects handle-locks (bit-and (System/identityHashCode handle) 63))
            (f))
     :default (f)))

(declare current-world)

(defn publishing
  "`publishing-in` the world of SCI's current context, or plain `(f)` outside
   a forkable context."
  [f]
  (publishing-in (current-world) f))

(defn- with-copy-section
  "The fork's copy: excludes every publication and slot write of `world`,
   never an evaluation."
  [^DenseWorld world f]
  #?(:clj
     (let [^ReentrantReadWriteLock publish (.-publish-gate world)
           ^ReentrantReadWriteLock slots (.-slot-gate world)]
       (when (or (pos? (.getReadHoldCount publish))
                 (pos? (.getReadHoldCount slots)))
         (throw (IllegalStateException.
                 "Cannot fork a SCI world from inside one of its publications.")))
       (let [p (.writeLock publish)
             c (.writeLock slots)]
         (.lock p)
         (try
           (.lock c)
           (try (f) (finally (.unlock c)))
           (finally (.unlock p)))))
     :default (f)))

(defn- with-coordination [coordination f]
  #?(:cljd (f)
     :clj (if coordination (locking coordination (f)) (f))
     :cljs (f)))

(defn- with-registry-lock [registry f]
  #?(:cljd (f)
     :clj (locking registry (f))
     :cljs (f)))

(defn- ensure-capacity! [^DenseWorld world required]
  (let [holder (.-cells-holder world)]
    (when (> required (cells-length @holder))
      (with-cells-write-lock
        world
        (fn []
          (let [old @holder
                old-n (cells-length old)]
            (when (> required old-n)
              (let [new-n (loop [n (max 16 old-n)]
                            (if (>= n required) n (recur (* 2 n))))
                    new (new-cells new-n)]
                (dotimes [i old-n]
                  (cells-set! new i (cells-get old i)))
                (vreset! holder new))))))))
  world)

(defn- new-world-cache-index
  "On the JVM a volatile with a WeakHashMap, see `renew-index!`."
  []
  #?(:clj (volatile! (WeakHashMap.))
     :cljs
     (when (and (exists? js/WeakRef) (exists? js/WeakMap))
       (let [refs (js/Set.)]
         {:refs refs
          :by-owner (js/WeakMap.)
          :registrations (volatile! 0)
          :finalizer (when (exists? js/FinalizationRegistry)
                       (js/FinalizationRegistry. (fn [ref] (.delete refs ref))))}))
     :cljd nil))

(defn- enter-lineage! [registry world]
  #?(:clj (let [^WeakHashMap worlds (:worlds (reclaimer registry))]
            (locking worlds (.put worlds world true))))
  world)

(defn- dense-world
  ([cells registry persistent?] (dense-world cells registry persistent? (volatile! nil)))
  ([cells registry persistent? plan-holder]
   (enter-lineage!
    registry
    (DenseWorld.
     (volatile! cells)
     registry
     #?(:cljd nil :clj (ReentrantReadWriteLock.) :cljs nil)
     #?(:cljd nil :clj (ReentrantReadWriteLock.) :cljs nil)
     #?(:cljd nil :clj (ReentrantReadWriteLock.) :cljs nil)
     (volatile! persistent?)
     (volatile! true)
     (atom nil)
     #?(:clj (java.util.concurrent.atomic.AtomicLong.) :default (volatile! 0))
     (delay (new-world-cache-index))
     ;; [registry-state plan]: `fork-plan`'s cache, one holder per lineage
     ;; (forks share it, as they share the registry)
     plan-holder))))

(defn new-world []
  (dense-world (new-cells 64)
               (atom {:next-slot 0 :descriptors {}
                      ;; {managed-index descriptor}; `reclaim!` drops those of collected owners
                      :managed-descriptors {} :next-managed 0 :reclaimer (new-reclaimer)
                      :world-caches (new-world-cache-index)})
               false))

(defn active-world-state []
  #?(:cljd (execution/active-world)
     :clj (let [state (.get ^ThreadLocal execution/current)]
            (aget ^objects state execution/active-world-index))
     :cljs (execution/active-world)))

(defn- install-active-world! [state active]
  (execution/set-active-world! state active)
  (if (and active (not (.-primary? ^ReadWorld active)))
    (let [^DenseWorld world (.-world ^ReadWorld active)]
      (execution/set-active-cells-holder! state (.-cells-holder world))
      (execution/set-active-registry! state (.-registry world)))
    (do
      (execution/set-active-cells-holder! state nil)
      (execution/set-active-registry! state nil)))
  active)

(defn- call-with-active-world [ctx f]
  (let [state #?(:cljd (execution/current-state)
                 :clj (.get ^ThreadLocal execution/current)
                 :cljs (execution/current-state))
        previous (execution/active-world state)
        previous-scope (execution/binding-scope state)
        active (:sci.impl/read-world ctx)]
    (install-active-world! state active)
    (execution/set-binding-scope! state (:sci.impl/world ctx))
    (execution/refresh-active-bindings! state)
    (try
      (f)
      (finally
        (install-active-world! state previous)
        (execution/set-binding-scope! state previous-scope)
        (execution/refresh-active-bindings! state)))))

(defn selected-world
  "The actual selected world, including the target selected during copying."
  []
  (when-let [^ReadWorld active (active-world-state)]
    (.-world active)))

(declare assert-accessible! record-late-cache-owner!)

(defn- index-owner! [index owner]
  (when-not index
    (throw (ex-info "This host has no weak cache-owner support."
                    {:type ::weak-cache-owners-unavailable})))
  #?(:clj
     (locking index (.put ^WeakHashMap @index owner true))
     :cljs
     (when-not (.has (:by-owner index) owner)
       (let [ref (js/WeakRef. owner)
             finalizer (:finalizer index)]
         (.set (:by-owner index) owner ref)
         (.add (:refs index) ref)
         (if finalizer
           (.register finalizer owner ref ref)
           ;; Without finalization notifications, incremental registration
           ;; periodically prunes dead refs. No owner is strongly retained.
           (when (= 64 (vswap! (:registrations index) inc))
             (vreset! (:registrations index) 0)
             (.forEach (:refs index)
                       (fn [entry]
                         (when-not (.deref entry)
                           (.delete (:refs index) entry))))))))
     :cljd nil))

(defn register-lazy-cache!
  "The built-in lazy owner has a realization in this world. Register every
   installation, including the copy into an unpublished fork."
  [^DenseWorld world owner]
  (assert-accessible! world)
  (index-owner! @(.-lazy-caches world) owner)
  (when-not @(.-open? world)
    (record-late-cache-owner! world owner))
  owner)

(defn register-world-cache!
  "Register an identity-based internal owner of fork-local realizations. The
   lineage index retains the owner weakly and does not allocate dense slots.
   Owners must implement both cache protocols and must not use content-based
   hashing/equality (in particular, the owner is not a sequence view)."
  [owner]
  (let [^DenseWorld world (or (selected-world) (:sci.impl/world store/*ctx*))]
    (when-not world
      (throw (ex-info "Managed caches must be registered inside an SCI context."
                      {:type ::missing-world})))
    (assert-accessible! world)
    (when-not (and (satisfies? IWorldCache owner)
                   (satisfies? IForkableWorldCache owner))
      (throw (ex-info "Managed cache owner must support fork and retirement."
                      {:type ::invalid-world-cache-owner})))
    (index-owner! (:world-caches @(.-registry world)) owner)
    (when-not @(.-open? world)
      (record-late-cache-owner! world owner)))
  owner)

(defn- index-owners [index]
  #?(:clj
     (if index
       (locking index (vec (.keySet ^WeakHashMap @index)))
       [])
     :cljs
     (if index
       (let [owners (volatile! [])]
         (.forEach (:refs index)
                   (fn [ref]
                     (if-let [owner (.deref ref)]
                       (vswap! owners conj owner)
                       (do (.delete (:refs index) ref)
                           (when-let [finalizer (:finalizer index)]
                             (.unregister finalizer ref))))))
         @owners)
       [])
     :cljd []))

#?(:clj
   (defn- renew-index!
     "Give `index` a map of only the owners that are alive. A WeakHashMap keeps
      the entries of collected owners until it is used again, and its table for
      good: megabytes when an evaluation made many lazy values and nothing ran
      since. The JVM itself holds such an entry until it has queued it, so wait
      for that, at most until `deadline` (System/nanoTime)."
     [index deadline]
     (let [[^WeakHashMap old alive]
           (locking index
             (let [owners (vec (.keySet ^WeakHashMap @index)) old @index
                   new (WeakHashMap.)]
               (doseq [owner owners] (.put new owner true))
               (vreset! index new)
               [old (count owners)]))]
       ;; nobody else has `old` any more; its size counts what is not queued yet
       (while (and (< (long alive) (.size old))
                   (neg? (- (System/nanoTime) (long deadline)))
                   (try (Thread/sleep 1) true
                        (catch InterruptedException _
                          (.interrupt (Thread/currentThread))
                          false)))))))

#?(:clj
   (defn release-dead-owners!
     "Let go of what the lineage of `registry` keeps of collected lazy values,
      see `renew-index!`. May wait for a moment: not for a caller with locks."
     [registry]
     (let [deadline (+ (System/nanoTime) 200000000)
           ^WeakHashMap worlds (:worlds (reclaimer registry))]
       (doseq [^DenseWorld world (locking worlds (vec (.keySet worlds)))
               :let [index (.-lazy-caches world)]
               :when (realized? index)]
         (renew-index! @index deadline)))))

(defn world-cache-owners
  "Snapshot the lineage-wide extension hooks and this world's built-in
   lazy cache owners. Sibling-only realizations need no fork or retire hook."
  ([]
   (if-let [world (or (selected-world) (:sci.impl/world store/*ctx*))]
     (world-cache-owners world)
     []))
  ([^DenseWorld world]
   (let [global (index-owners (:world-caches @(.-registry world)))
         local (.-lazy-caches world)]
     (if (realized? local)
       (into global (index-owners @local))
       global))))

;; Worlds an evaluation on this thread was admitted to (`call-admitted`):
;; e.g. the forms of one eval-string*, each entering the world separately.
#?(:cljd (def ^:private admitted (volatile! nil))
   :clj
   (def ^:private ^ThreadLocal admitted (ThreadLocal.))
   :default
   (def ^:private admitted (volatile! nil)))

(defn- admitted-worlds []
  #?(:clj (.get ^ThreadLocal admitted) :default @admitted))

(defn- assert-accessible!
  "Entering or reading `world` from outside it requires an open world. An
   evaluation already running in it (selected, or admitted on this thread)
   finishes there even after retirement."
  [^DenseWorld world]
  (when-not @(.-open? world)
    (when-not (or (identical? world (selected-world))
                  (some #(identical? world %) (admitted-worlds)))
      (assert-open! world)))
  world)

(declare reclaim-if-idle! #?(:clj reclaim!))

(defn- enter-world! [^DenseWorld world]
  #?(:clj (.incrementAndGet ^java.util.concurrent.atomic.AtomicLong (.-in-flight world))
     :default (vswap! (.-in-flight world) inc)))

(defn- leave-world! [^DenseWorld world]
  #?(:clj (reclaim! (.-registry world) false))
  (when (zero? #?(:clj (.decrementAndGet ^java.util.concurrent.atomic.AtomicLong (.-in-flight world))
                  :default (vswap! (.-in-flight world) dec)))
    (when-not @(.-open? world)
      ;; A failing cache owner keeps its cleanup pending; retire! retries it
      ;; (and reports the failure). It must not replace this evaluation's
      ;; own outcome.
      (try (reclaim-if-idle! world)
           (catch #?(:clj Throwable :cljs :default :cljd Object) _ nil)))))

(defn- in-flight [^DenseWorld world]
  #?(:clj (.get ^java.util.concurrent.atomic.AtomicLong (.-in-flight world))
     :default @(.-in-flight world)))

(defn- with-counted-entry
  "Run `f` as an entry into `world` from outside it: counted, so a retired
   world is cleared only after its last evaluation left. The count is taken
   before the open check: a retirement either sees it or this entry sees the
   world closed (and is refused, unless already admitted)."
  [^DenseWorld world f]
  (enter-world! world)
  (try
    (assert-accessible! world)
    (f)
    (finally (leave-world! world))))

(defn call-admitted
  "Run `f`, an evaluation of `ctx` that may enter its world several times
   (one eval-string*), as one evaluation: admitted while the world is open,
   it finishes even if the world is retired meanwhile."
  [ctx f]
  (if-let [world (:sci.impl/world ctx)]
    (with-counted-entry
      world
      (fn []
        (let [previous (admitted-worlds)]
          #?(:clj (.set ^ThreadLocal admitted (cons world previous))
             :default (vreset! admitted (cons world previous)))
          (try (f)
               (finally
                 #?(:clj (.set ^ThreadLocal admitted previous)
                    :default (vreset! admitted previous)))))))
    (f)))

(defn- with-world-access [^DenseWorld world f]
  ;; Inside the world (selected) the enclosing entry is already counted.
  (if (identical? world (selected-world))
    (f)
    (with-counted-entry world f)))

;; Worlds whose fork callbacks run on this thread. Such a callback can neither
;; fork nor retire its source: that would recurse into the same copy.
#?(:cljd (def ^:private copying (volatile! nil))
   :clj
   (def ^:private ^ThreadLocal copying (ThreadLocal.))
   :default
   (def ^:private copying (volatile! nil)))

(defn- copying-worlds []
  #?(:clj (.get ^ThreadLocal copying) :default @copying))

(defn- set-copying-worlds! [worlds]
  #?(:clj (.set ^ThreadLocal copying worlds) :default (vreset! copying worlds)))

(defn- with-copying [^DenseWorld world f]
  (let [previous (copying-worlds)]
    (set-copying-worlds! (cons world previous))
    (try (f) (finally (set-copying-worlds! previous)))))

(defn- assert-not-copying! [^DenseWorld world operation]
  (when (some #(identical? world %) (copying-worlds))
    (throw (ex-info (str "Cannot " (name operation)
                         " a SCI world from inside its active evaluation or copy.")
                    {:type ::active-world :operation operation}))))

(defn with-active-world
  "Run `f` with the context's world installed. Evaluation takes no world
  lock: a fork excludes only slot writers, for its copy, and a retirement
  only refuses new entries."
  [ctx f]
  (if-let [world (:sci.impl/world ctx)]
    (with-counted-entry world #(call-with-active-world ctx f))
    (f)))

(defn call-with-context
  "Run `f` with `ctx` installed as both SCI's dynamic context and active world.
  This is the host invocation boundary for interpreted values that outlive the
  top-level evaluation which produced them."
  [ctx f]
  (let [active (active-world-state)]
    (if (and (identical? store/*ctx* ctx)
             active
             (identical? (:sci.impl/world ctx)
                         (.-world ^ReadWorld active)))
      (f)
      (store/with-ctx ctx
        (with-active-world ctx f)))))

(defn current-world []
  (:sci.impl/world store/*ctx*))

(defn binding-scope
  "Return the currently executing world for dynamic-binding isolation. Nil
  denotes a host binding established outside managed SCI evaluation."
  []
  (execution/binding-scope))

(defn- descriptor [^DenseWorld world handle]
  (get-in @(.-registry world) [:descriptors handle]))

(defn slot-of
  "Return the value slot assigned to `handle`, or nil when it is not registered
  in this lineage. Intended for analyzer-time resolution."
  [world handle]
  (:value-slot (descriptor world handle)))

(defn- present-slot? [^DenseWorld world slot]
  ;; one snapshot: a retirement may replace the array between two reads
  (let [cells (current-cells world)]
    (and (some? slot)
         (< slot (cells-length cells))
         (not (identical? absent (cells-get cells slot))))))

(defn registered? [world handle]
  (when-let [desc (descriptor world handle)]
    (present-slot? world (:value-slot desc))))

(defn primary-world? []
  (let [active (active-world-state)]
    (if active
      (.-primary? ^ReadWorld active)
      (true? (:sci.impl/primary? store/*ctx*)))))

(defn mutable-primary-world? []
  (let [active (active-world-state)]
    (and active
         (.-primary? ^ReadWorld active)
         (not @(.-persistent? ^DenseWorld (.-world ^ReadWorld active))))))

(defn tracked? [handle]
  (when-let [^ReadWorld active (active-world-state)]
    (registered? (.-world active) handle)))

(defn- selected-var-ctx [handle]
  (let [active store/*ctx*
        active-world (:sci.impl/world active)]
    (or (when (and active-world (descriptor active-world handle)) active)
        (-world-home-ctx handle))))

(defn call-with-var-context
  "Run `f` in the active related world for `handle`, or in the Var's stable
  home world when invoked directly by the host. Shared built-in Vars have no
  home and retain their direct compatibility behavior."
  [handle f]
  (if-let [ctx (selected-var-ctx handle)]
    (call-with-context ctx f)
    (f)))

(defn- slot-value [^DenseWorld world slot fallback]
  (with-world-access
   world
   #(if (nil? slot)
      fallback
      (let [cells (current-cells world)]
        (if (>= slot (cells-length cells))
          fallback
          (let [v (cells-get cells slot)]
            (if (identical? absent v) fallback v)))))))

(defn value [handle fallback]
  (if-let [^ReadWorld active (active-world-state)]
    (let [world (.-world active)]
      (slot-value world (:value-slot (descriptor world handle)) fallback))
    fallback))

(defn var-value-at
  "Read a Var through a slot already resolved by the analyzer: its value in
   the active world, `absent` when that world has no realization of it (the
   caller then reads the Var fully, which consults its home), or `fallback`
   outside a forked world."
  [slot fallback]
  (if-let [holder (execution/active-cells-holder)]
    (let [cells @holder]
      (if (>= slot (cells-length cells))
        absent
        (cells-get cells slot)))
    fallback))

(declare read-through-home)

(defn- var-slot-read
  "Read a Var's value or meta slot in its selected world. When that world
   (a related one: parent, sibling) has no realization of the Var, its home
   world answers: its value while open, the retired error once retired,
   never the Var's raw root. The presence check runs inside the counted
   access, on one cells snapshot."
  [handle fallback slot-key]
  (let [ctx (selected-var-ctx handle)
        #?(:cljd ^ReadWorld? active :default ^ReadWorld active) (:sci.impl/read-world ctx)]
    (if (nil? active)
      fallback
      (let [^DenseWorld world (.-world active)
            slot (slot-key (descriptor world handle))]
        (with-world-access
         world
         (fn []
           (let [cells (current-cells world)
                 v (if (and (some? slot) (< slot (cells-length cells)))
                     (cells-get cells slot)
                     absent)]
             (cond
               (not (identical? absent v)) (if (.-primary? active) fallback v)
               :else (read-through-home handle world slot fallback)))))))))

(defn- read-through-home
  "The selected `world` has no realization of `handle`'s `slot`: read it in
   the handle's home world if that is another one (refused once retired),
   else `fallback`."
  [handle ^DenseWorld world slot fallback]
  (let [#?(:cljd ^ReadWorld? home-read :default ^ReadWorld home-read) (:sci.impl/read-world (-world-home-ctx handle))]
    (if (and home-read (not (identical? world (.-world home-read))))
      (let [^DenseWorld home-world (.-world home-read)]
        (with-world-access
         home-world
         #(if (.-primary? home-read)
            fallback
            (slot-value home-world slot fallback))))
      fallback)))

(defn var-value
  "Primary contexts retain their direct Var realization. Descendants resolve
  the stable Var handle through its dense lineage slot."
  [handle fallback]
  (var-slot-read handle fallback :value-slot))

(defn var-meta
  "A Var's metadata in its selected world. Unlike its value, metadata without
   a realization there falls back to the Var's own field (name, namespace),
   so printing a retired world's Var still works."
  [handle fallback]
  (let [ctx (selected-var-ctx handle)
        active (:sci.impl/read-world ctx)]
    (if (nil? active)
      fallback
      (let [world (.-world ^ReadWorld active)]
        (with-world-access
         world
         #(if (.-primary? ^ReadWorld active)
            fallback
            (slot-value world (:meta-slot (descriptor world handle)) fallback)))))))

(defn namespace-meta [handle fallback]
  (let [active (active-world-state)]
    (if (or (nil? active) (.-primary? ^ReadWorld active))
      fallback
      (let [world (.-world ^ReadWorld active)]
        (slot-value world (:value-slot (descriptor world handle)) fallback)))))

(defn- cell-value
  "The value of `slot` in `world`'s current cells, or `absent`. No access
   section: the caller is inside the world or holds a counted access."
  [^DenseWorld world slot]
  (if (nil? slot)
    absent
    (let [cells (current-cells world)]
      (if (< slot (cells-length cells))
        (cells-get cells slot)
        absent))))

(defn- declared?
  "Type data written by analysis only (`declare-type!`): the type is not
   defined in that world."
  [v]
  (boolean (:sci.impl/declared v)))

(defn- type-data-in
  "A Type's data in `rw`'s world, inside a counted access of that world: its
   realization while open (`fallback`, the host field, for a primary, which
   mirrors it there), `absent` when it has none (for an instance call also
   when it is only declared there), the retired error once retired."
  [handle ^ReadWorld rw instance-call? fallback]
  (let [^DenseWorld w (.-world rw)]
    (with-world-access
     w
     ;; a primary home defined the type and mirrors it in the host field
     #(if (.-primary? rw)
        fallback
        (let [v (cell-value w (:value-slot (descriptor w handle)))]
          (cond (identical? absent v) absent
                (and instance-call? (declared? v)) absent
                :else v))))))

(defn- own-definition
  "The active world's own realization of `handle`, `absent` if it has none
   (also when it only has the analysis-time declaration and `instance-call?`)."
  [^ReadWorld active handle instance-call?]
  (let [^DenseWorld aw (.-world active)
        v (cell-value aw (:value-slot (get (:descriptors @(.-registry aw)) handle)))]
    (if (and instance-call? (not (identical? absent v)) (declared? v))
      absent
      v)))

(declare type-data-at)

(defn type-data-of
  "A SCI Type's data, which holds the built-in interface methods of its
   instances (`types/type-call`):
   1. the active world's own realization (definitions resolve where they are
      invoked), read directly: its entry is already counted;
   2. else the type's home (the world that evaluated its definition), inside
      a counted access of the home: refused once retired, as for a Var;
   3. else the host field (`fallback`): a type never defined in a world, or
      registered in unrelated lineages.
   For a method lookup (`instance-call?`) a world that only has the
   analysis-time declaration has no definition. A type-level read takes the
   declaration as the world's own data, so a world forked between a type's
   analysis and its definition elsewhere keeps the bare declaration."
  [handle instance-call? fallback]
  (if-not (-world-tracked? handle)
    fallback
    (let [home-ctx (-world-home-ctx handle)]
      (type-data-at handle (when home-ctx (:sci.impl/read-world home-ctx))
                    instance-call? fallback))))

(defn type-data-at
  "`type-data-of` for a type known to be tracked, with its home's ReadWorld
   (nil when it has no unambiguous home): `sci.lang.Type` calls this with
   the home it holds, the hot path of every type method call."
  [handle #?(:cljd ^ReadWorld? home :default ^ReadWorld home) instance-call? fallback]
  (do
    (let [active (active-world-state)
          aw (when active (.-world ^ReadWorld active))]
      (if (and active (.-primary? ^ReadWorld active)
               home (identical? aw (.-world home)))
        ;; a primary that defined the type mirrors it in the host field
        fallback
        (let [v (if active (own-definition active handle instance-call?) absent)
              v (cond (not (identical? absent v))
                      (if (.-primary? ^ReadWorld active) fallback v)
                      (and home (not (identical? aw (.-world home))))
                      (type-data-in handle home instance-call? fallback)
                      :else absent)]
          (if (identical? absent v) fallback v))))))

(defn type-usable?
  "Whether the methods of SCI type `t` may run here: false when its home is
   retired and the active world has no definition of its own. Used where a
   method runs without reading the type's data first (CLJS native protocol
   slots, `toString`, invoke, printing)."
  [t]
  (if-not (and (some? t) (-world-tracked? t))
    true
    (let [home-ctx (-world-home-ctx t)
          #?(:cljd ^ReadWorld? home :default ^ReadWorld home) (when home-ctx (:sci.impl/read-world home-ctx))]
      (if (or (nil? home) @(.-open? ^DenseWorld (.-world home)))
        true
        (let [active (active-world-state)]
          (or (and active (not (identical? absent (own-definition active t true))))
              (try (assert-accessible! (.-world home)) true
                   (catch #?(:cljd Object :clj Exception :cljs :default) e
                     (if (retired-error? e) false (throw e))))))))))

(defn call-with-type-admitted
  "Printing an instance of SCI type `t`. `(render)` runs with `t`'s home
   admitted on this thread, held through rendering, so the home's retirement
   meanwhile cannot interrupt it. When the home is already retired (and the
   active world has no definition of its own), or rendering meets the
   engine's refusal of a retired world anywhere (a mutable field managed in
   a retired world, a method made in one), `(fallback e)` is called with
   that refusal (it may rethrow it, e.g. once staged output has streamed).
   Any other exception propagates."
  [t render fallback]
  (let [home-ctx (when (and (some? t) (-world-tracked? t)) (-world-home-ctx t))
        active (when home-ctx (active-world-state))]
    (try (if (or (nil? home-ctx)
                 (and active (not (identical? absent (own-definition active t true)))))
           (render)
           (call-admitted home-ctx render))
         (catch #?(:cljd Object :clj Exception :cljs :default) e
           (if (retired-error? e)
             (fallback e)
             (throw e))))))

(defn call-with-type-admitted-streaming
  "`call-with-type-admitted` for a printer that writes straight to its
   destination (the pretty printer): falls back only when the home is
   refused before rendering starts; a refusal while rendering propagates."
  [t render fallback]
  (let [started (volatile! false)]
    (call-with-type-admitted
     t
     #(do (vreset! started true) (render))
     (fn [e] (if @started (throw e) (fallback e))))))

(defn print-to
  "Print an instance of SCI type `t` to writer `out` with a user printer:
   `(render out)` writes straight to `out` (no staging, as upstream), with
   `t`'s home admitted through rendering. When the home is already retired
   the fallback form `(fallback)` is written instead. A refusal met after
   the printer started (another retired world it reads) propagates."
  [t out render fallback]
  (call-with-type-admitted-streaming
   t
   #(render out)
   (fn [_]
     (let [s (fallback)]
       #?(:clj (.write ^java.io.Writer out ^String s)
          :cljs (-write out s)
          :cljd (.write out s))))))

(defn assert-type-usable!
  "Refuse with the retired error unless `(type-usable? t)`."
  [t]
  (when-not (type-usable? t)
    (throw (retired-refusal)))
  nil)

(defn type-method
  "The method stored under `k` in the definition of type `t`, or nil."
  [t k]
  (get (-data-for t) k))

(defn type-data
  "A Type's data for a type-level read: see `type-data-of`."
  [handle fallback]
  (type-data-of handle false fallback))

(defn printing-entry
  "The entry `k` (a print-method or pprint dispatch) of type `type-meta` as
   its instances see it, or nil. Nil also when its home is retired: the
   printer then prints the default form and calls no user code."
  [type-meta k]
  (when type-meta
    (try (get (if (satisfies? ITypeData type-meta)
                (-data-for type-meta)
                (meta type-meta))
              k)
         (catch #?(:cljd Object :clj Exception :cljs :default) e
           (when-not (retired-error? e) (throw e))))))

(defn instance-print-method
  "The print-method of type `type-meta`, or nil (see `printing-entry`)."
  [type-meta]
  (printing-entry type-meta :sci.impl/print-method))

(defn own-type-data
  "The active world's own realization of `handle`'s data, else `(clone
   fallback)` (`clone` may be nil). Writes nothing."
  [handle fallback clone]
  (let [#?(:cljd ^DenseWorld? w :default ^DenseWorld w) (current-world)
        v (if w (cell-value w (:value-slot (descriptor w handle))) absent)]
    (if (identical? absent v)
      (if clone (clone fallback) fallback)
      v)))

(declare allocate-descriptor! alter-type-slot!)

(defn own-type-data!
  "The active world's own realization of `handle`'s data. A world without
   one first gets a copy of the authoritative data (`(read)`) through
   `clone` (copy-on-write): a write never mutates another world's data."
  [handle read clone mirror]
  (if-let [^DenseWorld w (current-world)]
    (let [{:keys [value-slot]} (or (descriptor w handle)
                                   (allocate-descriptor! w handle :type false clone))
          v (cell-value w value-slot)]
      (if-not (or (identical? absent v) (declared? v))
        v
        (let [base (read)
              own (dissoc (if clone (clone base) base) :sci.impl/declared)]
          ;; keeps a definition written meanwhile
          (alter-type-slot! w value-slot own identity [] mirror))))
    (read)))

(defn var-watches [handle fallback]
  (if-let [^ReadWorld active (:sci.impl/read-world (selected-var-ctx handle))]
    (let [world (.-world active)
          {:keys [watch-slot watch-fallback]} (descriptor world handle)]
      (if watch-slot
        (slot-value world watch-slot watch-fallback)
        fallback))
    fallback))

(defn- allocate-descriptor!
  "The descriptor of `handle` in `world`'s lineage registry, allocated with
   `value-fork-fn` (the copier `copy-cells!` runs under the copy locks) when
   new. Only SCI passes a copier here, and only a fixed one of its own: the
   CLJS type-data clone (`:type`), the ClojureDart method table (`:ref`). A
   Var's copier comes only from `install-var-fork-fns!`: no evaluation path
   gives or upgrades one. An existing `:type` descriptor without its copier
   (allocated by a data write before the definition) gets SCI's fixed one."
  [^DenseWorld world handle kind host-fork? value-fork-fn]
  (assert-accessible! world)
  (let [registry (.-registry world)]
    (with-registry-lock
      registry
      (fn []
        (if-let [desc (get-in @registry [:descriptors handle])]
          (if (and value-fork-fn (= :type kind) (= :type (:kind desc))
                   (nil? (:value-fork-fn desc)))
            (let [desc (assoc desc :value-fork-fn value-fork-fn)]
              (swap! registry assoc-in [:descriptors handle] desc)
              desc)
            desc)
          (let [start (:next-slot @registry)
                width (if (= :var kind) 2 1)
                desc (cond-> {:kind kind
                              :value-slot start
                              :host-fork? host-fork?}
                       value-fork-fn (assoc :value-fork-fn value-fork-fn)
                       (= :var kind) (assoc :meta-slot (inc start)))]
            (swap! registry
                   (fn [r]
                     (-> r
                         (assoc :next-slot (+ start width))
                         (assoc-in [:descriptors handle] desc))))
            desc))))))

(defn install-var-fork-fns!
  "Host install time only (`init` / `merge-opts` `:fork-fns`, and SCI's own
   `*loaded-libs*` from `init-env!`): give each Var in `fork-fns` (Var ->
   copier) that copy-time fork fn in `world`'s lineage registry. The copier
   then runs on the Var's value inside every later fork's copy section, under
   the source's locks, so it is trusted host code that never blocks, takes a
   lock or runs interpreted code.

   The registry is shared by every context of the lineage (forks and
   siblings): this is lineage policy, applying to all their later forks. A
   descriptor's copier is set once and never changes: installing the same fn
   again is a no-op, a different one is refused. A Var registered earlier
   without a copier receives it here (still a host call, never an
   evaluation). Nothing in evaluation, including Var metadata, installs or
   upgrades a copier."
  [^DenseWorld world fork-fns]
  (assert-accessible! world)
  (let [registry (.-registry world)]
    (with-registry-lock
      registry
      (fn []
        (doseq [[v f] fork-fns]
          (let [{:keys [kind value-fork-fn]}
                (allocate-descriptor! world v :var (not (-built-in? v)) nil)]
            (cond
              (not= :var kind)
              (throw (ex-info "A fork fn can only be installed for a SCI Var."
                              {:var v}))
              (nil? value-fork-fn)
              (swap! registry assoc-in [:descriptors v :value-fork-fn] f)
              (not (identical? f value-fork-fn))
              (throw (ex-info "A different fork fn is already installed for this Var in this lineage."
                              {:var v})))))))
    nil))

(defn- live-managed-owner? [owner-ref]
  (or (nil? owner-ref)
      #?(:cljd true
         :clj (some? (.get ^WeakReference owner-ref))
         :cljs (some? (.deref owner-ref)))))

#?(:clj
   (defn- clear-slots!
     "Clear `slots` of `world` unless a copy or a resize has it: false then.
      Never waits, so it is safe whatever locks the caller holds."
     [^DenseWorld world slots]
     (let [lock (.readLock ^ReentrantReadWriteLock (.-slot-gate world))]
       (if (.tryLock lock)
         (try
           (let [cells (current-cells world) n (cells-length cells)]
             (doseq [slot slots :when (< (long slot) n)]
               (cells-set! cells slot absent))
             true)
           (finally (.unlock lock)))
         false))))

#?(:clj
   (defn reclaim!
     "Clear the slots of managed owners (atoms, delays, promises, multimethods,
      instances with mutable fields) that were collected, in all worlds of the
      lineage, and forget their descriptors. Without it only a fork would drop
      them, and a world that is never forked would keep the values of every atom
      its code let go of. Costs a look at an empty queue when nothing was
      collected. Never waits: while a world is being copied the descriptors stay
      for the next call.
      The JVM clears a weak reference during a collection and queues it a while
      later. With `look?` the owners themselves are looked at instead, for a
      caller that comes right after a collection."
     [registry look?]
     (let [{:keys [^ReferenceQueue queue ^WeakHashMap worlds last pending]} (reclaimer registry)]
       (when (or look? (.poll queue) @pending)
         (while (.poll queue))
         (reset! pending false)
         (let [{:keys [managed-descriptors next-managed]} @registry
               dead (into {} (remove (comp live-managed-owner? :owner-ref val)) managed-descriptors)
               slots (into [] (mapcat :slots) (vals dead))]
           (reset! last next-managed)
           ;; A fork that adds a world meanwhile sweeps it itself (`copy-cells!`).
           (if (every? true? (mapv #(clear-slots! % slots)
                                   (locking worlds (vec (.keySet worlds)))))
             ;; no registry lock: its other updates keep these entries' absence
             (swap! registry update :managed-descriptors #(reduce dissoc % (keys dead)))
             (reset! pending true))))
       nil)))

(defn- reclaim-if-due!
  "While one evaluation makes many owners: `reclaim!` once an eighth as many are
   new as are alive, so that its cost per owner stays bounded."
  [registry managed-index]
  #?(:clj (when (<= (quot (count (:managed-descriptors @registry)) 8)
                    (- managed-index @(:last (reclaimer registry))))
            (reclaim! registry false))
     :default nil))

(defn register-managed!
  "Allocate dense slots whose owner carries the returned descriptor directly.
  Managed descriptors contain no owner reference, so an unreachable SCI ref is
  not retained by the lineage registry. `fork-indexes` names values that need
  host `Forkable`/`:fork-fn` processing when a child world is copied."
  [kind values fork-indexes]
  (let [^DenseWorld world (or (selected-world) (current-world))]
    (when-not world
      (throw (ex-info "Managed SCI state must be created inside an SCI context."
                      {:kind kind})))
    (assert-accessible! world)
    (let [registry (.-registry world)
          desc (with-registry-lock
                 registry
                 (fn []
                   (let [start (:next-slot @registry)
                         slots (mapv #(+ start %) (range (count values)))
                         fork-slots (mapv #(nth slots %) fork-indexes)
                         managed-index (:next-managed @registry)
                         desc {:kind kind
                               :managed-index managed-index
                               :slots slots
                               :fork-slots fork-slots
                               :owner-ref nil}]
                     (swap! registry
                            (fn [r]
                              (-> r
                                  (assoc :next-slot (+ start (count values)))
                                  (assoc :next-managed (inc managed-index))
                                  (assoc-in [:managed-descriptors managed-index] desc))))
                     desc)))]
      (reclaim-if-due! registry (:managed-index desc))
      (ensure-capacity! world (:next-slot @registry))
      (with-cells-read-lock
        world
        #(doseq [[slot value] (map vector (:slots desc) values)]
           (cells-set! (current-cells world) slot value)))
      (assoc desc :home world :registry registry))))

(defn attach-managed-owner!
  "Attach weak ownership after constructing a self-described handle. The
  owner is never retained strongly by the lineage registry."
  [registry managed-index owner]
  (let [owner-ref #?(:cljd nil
                     :clj (WeakReference. owner ^ReferenceQueue (:queue (reclaimer registry)))
                     :cljs (when (exists? js/WeakRef) (js/WeakRef. owner)))]
    (when owner-ref
      (with-registry-lock
        registry
        #(swap! registry assoc-in
                [:managed-descriptors managed-index :owner-ref]
                owner-ref)))
    owner))

(defn- retirement-cache-owners [^DenseWorld world]
  (let [legacy (keep (fn [{:keys [owner-ref]}]
                       #?(:cljd nil
                          :clj (when owner-ref (.get ^WeakReference owner-ref))
                          :cljs (when owner-ref (.deref owner-ref))))
                     (vals (:managed-descriptors @(.-registry world))))
        seen #?(:clj (IdentityHashMap.) :cljs (js/Set.) :cljd nil)]
    (into []
          (filter (fn [owner]
                    (and (satisfies? IWorldCache owner)
                         #?(:clj (when-not (.containsKey ^IdentityHashMap seen owner)
                                   (.put ^IdentityHashMap seen owner true)
                                   true)
                            :cljs (when-not (.has seen owner)
                                    (.add seen owner)
                                    true)
                            :cljd true))))
          (concat legacy (world-cache-owners world)))))

(defn retired-cache-entry
  "The realization `owner` held for the retired `world` when it was retired,
   or nil. Evaluations still running in a retired world read their caches
   here after the owners released them."
  [^DenseWorld world owner]
  (when-let [r @(.-retirement world)]
    (get (:retained @r) owner)))

(defn- retirement-state [^DenseWorld world]
  (or @(.-retirement world)
      (do (compare-and-set! (.-retirement world) nil
                            (atom {:retained {} :late [] :done? false}))
          @(.-retirement world))))

(defn- record-late-cache-owner!
  "A cache owner registered into a world after it was closed (by an
   evaluation still running there): released when the world is cleared."
  [^DenseWorld world owner]
  (swap! (retirement-state world) update :late (fnil conj []) owner))

(defn retire-world!
  "Retire one interpreter world now. New evaluations and forks are refused;
   evaluations already running in it finish against it. Managed cache owners
   release their world-specific state (the world keeps what running
   evaluations still need). When no evaluation is in the world, now or once
   the last one leaves, its cells and retained caches are cleared; the small
   closed world remains for Vars whose home it is, which then refuse access.
   This does not close foreign host resources or retire sibling worlds. Safe
   to repeat after a failed cache cleanup."
  [^DenseWorld world]
  (assert-not-copying! world :retire)
  (vreset! (.-open? world) false)
  (let [r (retirement-state world)]
    (when-not (:done? @r)
      ;; A slot section: a fork whose copy is in progress copies the caches
      ;; before they are released (this waits for that copy only); a fork
      ;; starting later finds the world closed inside its own copy section.
      (with-cells-read-lock
        world
        (fn []
          (let [owners (retirement-cache-owners world)
                retained (reduce (fn [m owner]
                                   (if-let [entry (when (satisfies? IRetainedWorldCache owner)
                                                    (-world-cache-entry owner world))]
                                     (assoc m owner entry)
                                     m))
                                 {} owners)]
            ;; Published before any owner releases its entry: a running
            ;; evaluation that misses the owner's entry finds this one.
            (swap! r update :retained merge retained)
            (doseq [owner owners]
              (-retire-world-cache! owner world))
            (swap! r assoc :done? true)))))
    ;; Also on a retry after the scan completed: a final clear may still be
    ;; pending (a late cache owner whose cleanup failed).
    (when (zero? (in-flight world))
      (reclaim-if-idle! world)))
  nil)

(defn- reclaim-if-idle!
  "Clear a retired world once no evaluation is in it: its cells and the
   caches retirement kept for running evaluations. The closed world object
   stays as long as a Var's home refers to it, so a later access through
   such a Var is refused, never answered from a fallback. Runs in a slot
   section (after a fork copy in progress); idempotent."
  [^DenseWorld world]
  (when-let [r @(.-retirement world)]
    (when (:done? @r)
      (with-cells-read-lock
        world
        (fn []
          (when (zero? (in-flight world))
            (vreset! (.-cells-holder world) (new-cells 0))
            (swap! r assoc :retained {})
            ;; One at a time: a failure leaves only the owners still pending,
            ;; for retire! to retry.
            (doseq [owner (:late @r)]
              (-retire-world-cache! owner world)
              (swap! r update :late (fn [late] (into [] (remove #(identical? owner %)) late)))))))))
  nil)

(defn- fork-cleanup-failure [error cleanup-error target previous]
  (ex-info "SCI fork failed and its unpublished world requires cleanup recovery."
           (cond-> {:type ::fork-cleanup-failed
                    :fork-error error
                    :cleanup-error cleanup-error
                    :recovery-world target}
             previous (assoc :previous-recovery-failure previous))
           error))

(defn fork-recovery?
  "Whether a failure retains an unpublished fork target for cleanup retry."
  [error]
  (let [{:keys [type recovery-world]} (ex-data error)]
    (boolean (and (= ::fork-cleanup-failed type)
                  (instance? DenseWorld recovery-world)
                  (not @(.-open? ^DenseWorld recovery-world))))))

(defn recover-failed-fork!
  "Retry cleanup of the unpublished target retained by a failed SCI fork.
   Never re-executes the fork or changes its source. A subsequent cleanup
   failure retains the same target and original failure for another retry."
  [error]
  (let [{:keys [fork-error recovery-world]} (ex-data error)]
    (when-not (fork-recovery? error)
      (throw (ex-info "Expected an SCI fork cleanup recovery failure."
                      {:type ::invalid-fork-recovery})))
    (try
      (retire-world! recovery-world)
      (catch #?(:clj Throwable :cljs :default :cljd Object) cleanup-error
        (throw (fork-cleanup-failure fork-error cleanup-error recovery-world error)))))
  nil)

(defn- sweep-managed!
  "Clear the slots of collected owners in `worlds`, by the descriptors of
   `registry-state`."
  [registry-state worlds]
  (reduce-kv (fn [_ _ {:keys [owner-ref slots]}]
               (when-not (live-managed-owner? owner-ref)
                 (doseq [world worlds
                         :let [cells (current-cells world)]
                         slot slots
                         :when (< slot (cells-length cells))]
                   (cells-set! cells slot absent))))
             nil (:managed-descriptors registry-state)))

(defn managed-value
  "Read a self-described managed slot in the active related world, falling
  back to the owner's creation world outside managed evaluation."
  [home registry slot]
  (let [state (execution/current-state)]
    (if (identical? registry (execution/active-registry state))
      ;; The active world: an evaluation running there finishes even after
      ;; the world was retired.
      (do
        (let [cells @(execution/active-cells-holder state)
              value (if (>= slot (cells-length cells))
                      absent
                      (cells-get cells slot))]
          (if (identical? value absent)
            (slot-value home slot absent)
            value)))
      (slot-value home slot absent))))

(defn managed-value-in
  "Read a managed slot from an already selected world."
  [world home slot]
  (if (identical? world home)
    (slot-value world slot absent)
    (let [value (slot-value world slot absent)]
      (if (identical? value absent)
        (slot-value home slot absent)
        value))))

(defn- call-with-managed-mutation [^DenseWorld home registry f]
  (let [active (active-world-state)
        related? (and active
                      (identical? registry
                                  (.-registry ^DenseWorld
                                              (.-world ^ReadWorld active))))
        ^DenseWorld world (if related? (.-world ^ReadWorld active) home)]
    (with-world-access world #(f world))))

(defn managed-swap!
  "CAS a directly described slot. The logical fallback represents a slot
  allocated in another branch but not yet realized in the selected world."
  ([home registry slot f args validate! notify!]
   (managed-swap! home registry slot f args validate! notify! nil nil))
  ([home registry slot f args validate! notify! coordination]
   (managed-swap! home registry slot f args validate! notify!
                  coordination nil))
  ([home registry slot f args validate! notify! coordination validation-current?]
   (call-with-managed-mutation
    home registry
    (fn [^DenseWorld world]
      (ensure-capacity! world (inc slot))
      (loop []
        (let [cells (current-cells world)
              raw-old (cells-get cells slot)
              old (if (identical? absent raw-old)
                    (slot-value home slot absent)
                    raw-old)
              new (if (nil? args) (f old) (apply f old args))
              validation (validate! world new)
              committed
              (with-coordination
                coordination
                #(with-cells-read-lock
                   world
                   (fn []
                     (let [cells (current-cells world)
                           current (cells-get cells slot)]
                       (if (or (not (identical? current raw-old))
                               (and validation-current?
                                    (not (validation-current? world validation))))
                         ::retry
                         (if (cells-cas! cells slot current new)
                           [validation old new]
                           ::retry))))))]
          (if (identical? ::retry committed)
            (recur)
            (let [[validation old new] committed]
              (notify! world validation old new)
              new))))))))

(defn managed-reset!
  ([home registry slot new validate! notify!]
   (managed-reset! home registry slot new validate! notify! nil nil))
  ([home registry slot new validate! notify! coordination]
   (managed-reset! home registry slot new validate! notify! coordination nil))
  ([home registry slot new validate! notify! coordination validation-current?]
   (managed-swap! home registry slot (constantly new) nil
                  validate! notify! coordination validation-current?)))

(defn managed-assoc!
  "Associate one key in a managed persistent-map slot without the generic
  callback/validation path. Used by mutable SCI deftype fields."
  [home registry slot k value]
  (call-with-managed-mutation
   home registry
   (fn [^DenseWorld world]
     (ensure-capacity! world (inc slot))
     (with-cells-read-lock
       world
       #(loop []
          (let [cells (current-cells world)
                raw-old (cells-get cells slot)
                old (if (identical? absent raw-old)
                      (slot-value home slot {})
                      raw-old)
                new (assoc old k value)]
            (if (cells-cas! cells slot raw-old new)
              value
              (recur))))))))

(defn managed-compare-and-set!
  ([home registry slot expected new validate! notify!]
   (managed-compare-and-set! home registry slot expected new
                             validate! notify! nil nil))
  ([home registry slot expected new validate! notify! coordination]
   (managed-compare-and-set! home registry slot expected new
                             validate! notify! coordination nil))
  ([home registry slot expected new validate! notify! coordination validation-current?]
   (call-with-managed-mutation
    home registry
    (fn [^DenseWorld world]
      (ensure-capacity! world (inc slot))
      (let [[raw-old old]
            (with-cells-read-lock
              world
              #(let [raw-old (cells-get (current-cells world) slot)]
                 [raw-old (if (identical? absent raw-old)
                            (slot-value home slot absent)
                            raw-old)]))]
        (if-not (identical? expected old)
          false
          (let [validation (validate! world new)
                result
                (with-coordination
                  coordination
                  #(with-cells-read-lock
                     world
                     (fn []
                       (let [cells (current-cells world)]
                         (if (or (not (identical? raw-old
                                                 (cells-get cells slot)))
                                 (and validation-current?
                                      (not (validation-current? world validation))))
                           false
                           (if (cells-cas! cells slot raw-old new)
                             [validation old new]
                             false))))))]
            (if (vector? result)
              (let [[validation old new] result]
                (notify! world validation old new)
                true)
              false))))))))

(defn managed-update-control-with-value!
  "Atomically validate the selected value and update a related control slot.
  `coordination` must be the same stable handle used by value commits."
  [home registry value-slot control-slot coordination validate-value! update-control]
  (call-with-managed-mutation
   home registry
   (fn [^DenseWorld world]
     (ensure-capacity! world (inc (max value-slot control-slot)))
     (loop []
       (let [{:keys [raw-value raw-control value control]}
             (with-cells-read-lock
               world
               #(let [cells (current-cells world)
                      raw-value (cells-get cells value-slot)
                      raw-control (cells-get cells control-slot)]
                  {:raw-value raw-value
                   :raw-control raw-control
                   :value (if (identical? absent raw-value)
                            (slot-value home value-slot absent)
                            raw-value)
                   :control (if (identical? absent raw-control)
                              (slot-value home control-slot absent)
                              raw-control)}))
             _ (validate-value! value)
             result
             (with-coordination
               coordination
               #(with-cells-read-lock
                  world
                  (fn []
                    (let [cells (current-cells world)]
                      (if (or (not (identical? raw-value
                                              (cells-get cells value-slot)))
                              (not (identical? raw-control
                                              (cells-get cells control-slot))))
                        ::retry
                        (if (cells-cas! cells control-slot raw-control
                                        (update-control control))
                          ::committed
                          ::retry))))))]
         (if (identical? ::retry result)
           (recur)
           nil))))))

(defn- mirror!
  "Inside a slot section, after `slot` was written: make the host object of a
   primary world (`mirror` writes it, no user code) agree with the slot.
   Concurrent writers each re-read the slot after mirroring it, so the last
   mirror leaves the host object equal to the slot."
  [^DenseWorld world slot mirror]
  (when mirror
    (loop []
      (let [v (cells-get (current-cells world) slot)]
        (mirror v)
        (when-not (identical? v (cells-get (current-cells world) slot))
          (recur))))))

(defn register!
  ([handle value]
   (register! handle value nil))
  ([handle value value-fork-fn]
   (when-let [^DenseWorld world (current-world)]
     (let [{:keys [value-slot]}
           (allocate-descriptor! world handle :ref true value-fork-fn)]
       (ensure-capacity! world (inc value-slot))
       (with-cells-read-lock
         world #(cells-set! (current-cells world) value-slot value))))
   handle))

(defn- allocate-var-watch-slot! [^DenseWorld world handle fallback]
  (let [registry (.-registry world)]
    (with-registry-lock
      registry
      (fn []
        (let [desc (descriptor world handle)]
          (if (:watch-slot desc)
            desc
            (let [slot (:next-slot @registry)
                  desc (assoc desc
                              :watch-slot slot
                              :watch-fallback fallback)]
              (swap! registry
                     (fn [r]
                       (-> r
                           (assoc :next-slot (inc slot))
                           (assoc-in [:descriptors handle] desc))))
              desc)))))))

(defn register-var!
  "Write a Var's value and metadata (and watches) in one slot section.
   `mirror-root`, when given, writes the primary world's Var root in that
   same section (see `mirror!`)."
  ([handle value m]
   (register-var! handle value m nil nil))
  ([handle value m watches]
   (register-var! handle value m watches nil))
  ([handle value m watches mirror-root]
   ;; Built-in-ness is the Var's trusted flag, never `m`; `m` never gives a
   ;; copier (`install-var-fork-fns!`).
   (when-let [^DenseWorld world (current-world)]
     (let [built-in? (-built-in? handle)
           _ (-mark-world-tracked! handle (when-not built-in? store/*ctx*))
           {:keys [value-slot meta-slot]}
           (allocate-descriptor! world handle :var (not built-in?) nil)
           watch-slot (when (seq watches)
                        (:watch-slot (allocate-var-watch-slot! world handle watches)))]
       (ensure-capacity! world (inc (max meta-slot (or watch-slot 0))))
       (with-cells-read-lock
         world
         #(let [cells (current-cells world)]
            (cells-set! cells value-slot value)
            (cells-set! cells meta-slot m)
            (when watch-slot (cells-set! cells watch-slot watches))
            (mirror! world value-slot mirror-root)))))
   handle))

(defn register-namespace! [handle m]
  (when-let [^DenseWorld world (current-world)]
    (let [{:keys [value-slot]}
          (allocate-descriptor! world handle :namespace false nil)]
      (ensure-capacity! world (inc value-slot))
      (with-cells-read-lock
        world
        #(let [cells (current-cells world)]
           (when (identical? absent (cells-get cells value-slot))
             (cells-set! cells value-slot m))))))
  handle)

(defn declare-type!
  "Analysis of a deftype: the type's slot holds its declaration `data` (its
   name, marked `:sci.impl/declared`) before the namespace mapping publishes the
   type, so a fork in between keeps it undefined. Marks no home: the world
   that evaluates the deftype defines the type (`-create-type`)."
  [handle data value-fork-fn]
  (when-let [^DenseWorld world (current-world)]
    (let [{:keys [value-slot]}
          (allocate-descriptor! world handle :type false value-fork-fn)]
      (ensure-capacity! world (inc value-slot))
      (with-cells-read-lock
        world
        #(let [cells (current-cells world)]
           (when (identical? absent (cells-get cells value-slot))
             (cells-set! cells value-slot data))))))
  handle)

(defn elect-type-home!
  "After a successful definition of type `handle` in the current world: make
   that world its home unless one was elected before (a CAS on the Type)."
  [handle]
  (when (current-world)
    (-mark-world-tracked! handle store/*ctx*))
  handle)

(defn define-type-slot!
  "`-create-type`, before it writes the definition (`setVal`, mirrored in a
   primary's host field) and elects the home (`elect-type-home!`): the type's
   descriptor in the current world, with the clone fn forks use."
  [handle value-fork-fn]
  (when-let [^DenseWorld world (current-world)]
    (let [{:keys [value-slot]}
          (allocate-descriptor! world handle :type false value-fork-fn)]
      (ensure-capacity! world (inc value-slot))))
  handle)

(defn own-realization
  "The current world's own slot value of type `handle` (also a declaration),
   or nil: no home or host-field lookup (a fork copying a CLJS instance)."
  [handle]
  ;; the selected world: during a fork's copy, the child
  (when-let [^DenseWorld w (selected-world)]
    (let [v (cell-value w (:value-slot (descriptor w handle)))]
      (when-not (identical? absent v) v))))

(defn- reset-slot! [^DenseWorld world slot value mirror]
  (if (nil? slot)
    ::no-world
    (do
      (ensure-capacity! world (inc slot))
      (with-cells-read-lock
        world #(do (cells-set! (current-cells world) slot value)
                   (mirror! world slot mirror)
                   value)))))

(defn reset-value!
  "Reset a tracked slot; `mirror` (optional) writes the primary world's host
   object in the same slot section."
  ([handle value] (reset-value! handle value nil))
  ([handle value mirror]
   (if-let [world (current-world)]
     (reset-slot! world (:value-slot (descriptor world handle)) value mirror)
     ::no-world)))

(defn- primary-slot [^DenseWorld world handle]
  (when-let [slot (:value-slot (descriptor world handle))]
    (when (present-slot? world slot) slot)))

(defn mutable-primary-write!
  "Write `value` to the host object of `handle` (a volatile) in a
   still-mutable primary world: `(write-root! value)` inside one slot
   section, so the first fork's realization (which holds the section
   exclusively) reads the root before or after the write, never in between
   related writes. If the realization happened meanwhile, the write takes the
   realized path: slot first, then the root mirrored from it."
  [handle value write-root!]
  (if-let [^ReadWorld active (active-world-state)]
    (let [^DenseWorld world (.-world active)]
      (with-cells-read-lock
        world
        #(if-let [slot (when @(.-persistent? world) (primary-slot world handle))]
           (do (cells-set! (current-cells world) slot value)
               (mirror! world slot write-root!))
           (write-root! value)))
      value)
    (do (write-root! value) value)))

(defn sync-primary-root!
  "After a root write to `handle` that ran user code (a host atom's swap!)
   in a primary world: once that world is realized, make its slot agree with
   the current root (`read-root`). Each syncing writer re-reads the root after
   writing the slot, so the last one leaves them equal. The root write itself
   precedes this section; no JVM/CLJS path tracks a host atom."
  [handle read-root]
  (when-let [^ReadWorld active (active-world-state)]
    (let [^DenseWorld world (.-world active)]
      (when (and (.-primary? active) @(.-persistent? world))
        (when-let [slot (primary-slot world handle)]
          (with-cells-read-lock
            world
            #(loop []
               (let [r (read-root)]
                 (cells-set! (current-cells world) slot r)
                 (when-not (identical? r (read-root)) (recur)))))))))
  nil)

(defn reset-var-meta!
  ([handle m] (reset-var-meta! handle m nil))
  ([handle m mirror]
   (if-let [^DenseWorld world (current-world)]
     (let [{:keys [meta-slot]} (or (descriptor world handle)
                                   (allocate-descriptor! world handle :var
                                                         (not (-built-in? handle))
                                                         nil))]
       (reset-slot! world meta-slot m mirror))
     ::no-world)))

(defn reset-namespace-meta!
  ([handle m] (reset-namespace-meta! handle m nil))
  ([handle m mirror]
   (if-let [^DenseWorld world (current-world)]
     (let [{:keys [value-slot]}
           (or (descriptor world handle)
               (allocate-descriptor! world handle :namespace false nil))]
       (reset-slot! world value-slot m mirror))
     ::no-world)))

(defn reset-type-data!
  ([handle data] (reset-type-data! handle data nil))
  ([handle data mirror]
   (if-let [^DenseWorld world (current-world)]
     (let [{:keys [value-slot]}
           (or (descriptor world handle)
               (allocate-descriptor! world handle :type false nil))]
       (reset-slot! world value-slot data mirror))
     ::no-world)))

(defn- alter-slot!
  "Apply `f` (user code) outside every lock, then CAS the result in a slot
   section; retry when the slot changed meanwhile."
  [^DenseWorld world slot fallback f args mirror]
  (ensure-capacity! world (inc slot))
  (loop []
    (let [raw-old (cells-get (current-cells world) slot)
          old (if (identical? absent raw-old) fallback raw-old)
          new (apply f old args)]
      (if (with-cells-read-lock
            world
            #(when (cells-cas! (current-cells world) slot raw-old new)
               (mirror! world slot mirror)
               true))
        new
        (recur)))))

(defn alter-var-meta!
  ([handle fallback f args] (alter-var-meta! handle fallback f args nil))
  ([handle fallback f args mirror]
   (if-let [^DenseWorld world (current-world)]
     (let [{:keys [meta-slot]} (or (descriptor world handle)
                                   (allocate-descriptor! world handle :var
                                                         (not (-built-in? handle))
                                                         nil))]
       (alter-slot! world meta-slot fallback f args mirror))
     ::no-world)))

(defn alter-namespace-meta!
  ([handle fallback f args] (alter-namespace-meta! handle fallback f args nil))
  ([handle fallback f args mirror]
   (if-let [^DenseWorld world (current-world)]
     (let [{:keys [value-slot]}
           (or (descriptor world handle)
               (allocate-descriptor! world handle :namespace false nil))]
       (alter-slot! world value-slot fallback f args mirror))
     ::no-world)))

(defn- alter-type-slot!
  "`alter-slot!` for type data: a slot holding only the analysis-time
   declaration starts from `fallback` (the defining world's data), so a
   change in a world that has not defined the type copies the definition."
  [^DenseWorld world slot fallback f args mirror]
  (ensure-capacity! world (inc slot))
  (loop []
    (let [raw-old (cells-get (current-cells world) slot)
          old (if (or (identical? absent raw-old) (declared? raw-old)) fallback raw-old)
          new (apply f old args)]
      (if (with-cells-read-lock
            world
            #(when (cells-cas! (current-cells world) slot raw-old new)
               (mirror! world slot mirror)
               true))
        new
        (recur)))))

(defn alter-type-data!
  ([handle fallback f args] (alter-type-data! handle fallback f args nil))
  ([handle fallback f args mirror]
   (if-let [^DenseWorld world (current-world)]
     (let [{:keys [value-slot]}
           (or (descriptor world handle)
               (allocate-descriptor! world handle :type false nil))]
       (alter-type-slot! world value-slot fallback f args mirror))
     ::no-world)))

(defn alter-var-watches! [handle fallback f args]
  (if-let [^DenseWorld world (current-world)]
    (let [{:keys [watch-slot]}
          (allocate-var-watch-slot! world handle fallback)]
      (alter-slot! world watch-slot fallback f args nil))
    ::no-world))

(defn swap-value!
  "Atomically update one tracked slot. Unrelated SCI atoms do not contend and
  cannot cause `f` to be retried. `f` and `validate!` run outside every lock."
  [handle f args validate! notify!]
  (let [^DenseWorld world (current-world)
        slot (:value-slot (descriptor world handle))]
    (loop []
      (let [old (cells-get (current-cells world) slot)
            new (apply f old args)]
        (validate! new)
        (if (with-cells-read-lock
              world #(cells-cas! (current-cells world) slot old new))
          (do (notify! old new) new)
          (recur))))))

(defn reset-tracked! [handle new validate! notify!]
  (swap-value! handle (constantly new) nil validate! notify!))

(defn compare-and-set-tracked! [handle expected new validate! notify!]
  (let [^DenseWorld world (current-world)
        slot (:value-slot (descriptor world handle))
        old (cells-get (current-cells world) slot)]
    (if-not (identical? expected old)
      false
      (do
        (validate! new)
        (if (with-cells-read-lock
              world #(cells-cas! (current-cells world) slot old new))
          (do (notify! old new) true)
          false)))))

(defn active-ctx
  "Use the currently evaluating descendant context for an interpreted closure.
  Unrelated SCI contexts cannot capture one another accidentally."
  [captured]
  (let [active store/*ctx*]
    (if (and active
             (identical? (:sci.impl/lineage captured)
                         (:sci.impl/lineage active)))
      active
      captured)))

;; A primary world reads its host objects (Var roots, volatiles) directly
;; until its first fork. Every write through SCI to such a host object runs
;; in a slot section (with its slot once realized; a still-mutable volatile
;; root via `mutable-primary-write!`), so this realization, holding the
;; sections exclusively, reads a consistent set of roots. Only a host atom's
;; swap! (user code, not tracked on JVM/CLJS) writes its root outside one.
(defn- realize-primary! [^DenseWorld world snapshot-value snapshot-var-meta]
  (when-not @(.-persistent? world)
    (vreset! (.-persistent? world) true)
    (doseq [[handle {:keys [kind value-slot meta-slot]}]
            (:descriptors @(.-registry world))]
      (when (present-slot? world value-slot)
        (cells-set! (current-cells world) value-slot (snapshot-value handle))
        (when (= :var kind)
          (cells-set! (current-cells world) meta-slot (snapshot-var-meta handle))))))
  world)

(defn- call-with-selected-world
  ([world f] (call-with-selected-world world false f))
  ([^DenseWorld world primary? f]
   (let [state #?(:cljd (execution/current-state)
                  :clj (.get ^ThreadLocal execution/current)
                  :cljs (execution/current-state))
         previous (execution/active-world state)
         previous-scope (execution/binding-scope state)]
     (install-active-world! state (ReadWorld. world primary?))
     (execution/set-binding-scope! state world)
     (execution/refresh-active-bindings! state)
     (try
       (f)
       (finally
         (install-active-world! state previous)
         (execution/set-binding-scope! state previous-scope)
         (execution/refresh-active-bindings! state))))))

(defn- compute-fork-plan
  "One pass over the descriptors: the value-fork-fn slots, the host-fork
   slots, the managed fork slots and the handles. Membership in `:handles`
   concerns stable handle identity: hashing arbitrary root values could
   realize managed lazy sequences before fork-value even sees them (and run
   arbitrary host hash/equals methods). Built once and only read afterwards."
  [registry-state]
  (let [handles #?(:clj (IdentityHashMap.) :cljs (js/Set.) :cljd (volatile! []))
        [value-forks host-fork-slots]
        (reduce-kv (fn [[vf hf] handle {:keys [value-slot host-fork? value-fork-fn]}]
                     #?(:clj (.put ^IdentityHashMap handles handle true)
                        :cljs (.add handles handle)
                        :cljd (vswap! handles conj handle))
                     (cond
                       value-fork-fn [(conj! vf [value-slot value-fork-fn]) hf]
                       host-fork? [vf (conj! hf value-slot)]
                       :else [vf hf]))
                   [(transient []) (transient [])]
                   (:descriptors registry-state))]
    {:value-forks (persistent! value-forks)
     :host-fork-slots (persistent! host-fork-slots)
     :managed-fork-slots (persistent!
                          (reduce (fn [acc {:keys [fork-slots]}] (reduce conj! acc fork-slots))
                                  (transient []) (vals (:managed-descriptors registry-state))))
     :handles #?(:cljd @handles :default handles)}))

(defn- fork-plan
  "What a fork of `world` does per descriptor of `registry-state` (the
   lineage's registry snapshot a copy was cut at): derived from the
   descriptors alone, so computed once per registry change instead of once
   per fork. Cached in a holder the lineage shares, as it shares the
   registry: the entry `[registry-state plan]` is one immutable value read
   at once and checked by identity, so concurrent forks at most recompute.
   `fork-world` computes it before the copy section; inside, a registry
   changed since then recomputes it there (pure allocation, identity
   hashing, no user code, no wait)."
  [^DenseWorld world registry-state]
  (let [cache (.-fork-plan world)
        [cached plan] @cache]
    (if (identical? cached registry-state)
      plan
      (let [plan (compute-fork-plan registry-state)]
        (vreset! cache [registry-state plan])
        plan))))

(defn- copy-cells!
  "Inside the copy section: the source's cells as a new unpublished world
   (sharing the lineage registry) and the registry state they were cut at."
  [^DenseWorld world]
  (let [;; In the lineage's index before the registry is read: see the sweep below.
        ^DenseWorld target-world (dense-world (new-cells 0) (.-registry world) true (.-fork-plan world))
        source (current-cells world)
        registry-state @(.-registry world)
        logical-n (:next-slot registry-state)
        ;; The registry is shared by siblings, but each world's physical array
        ;; only grows when that world allocates. Sibling-only slots are absent.
        target (copy-of-cells source (max 16 logical-n) logical-n)]
    (vreset! (.-cells-holder target-world) target)
    ;; After the target's cells are in place: a concurrent `reclaim!` either
    ;; clears them, or found the target empty and its owners are dead here too.
    (sweep-managed! registry-state [world target-world])
    ;; Descriptor fork fns snapshot SCI-owned mutable state (loaded-libs ref,
    ;; CLJS type data, ClojureDart method tables) or apply host `:fork-fns`
    ;; policy, so they run here, cut with the cells and the environment.
    ;; Only SCI and the host install them (`install-var-fork-fns!`), never
    ;; evaluation or Var metadata: they never block or run user code. They
    ;; establish target-local realizations before host Forkable values see
    ;; the child world.
    (doseq [[value-slot value-fork-fn] (:value-forks (fork-plan world registry-state))
            :when (< value-slot logical-n)
            :let [v (cells-get target value-slot)]
            :when (not (identical? absent v))]
      (cells-set! target value-slot (value-fork-fn v)))
    [target-world
     registry-state
     ;; Which world-held Futures were done at the cut: the fork policy shares
     ;; those and forks the others as pending-at-the-cut (`sci.fork`).
     #?(:clj (let [done (IdentityHashMap.)]
               (dotimes [i logical-n]
                 (let [v (cells-get target i)]
                   (when (and (instance? java.util.concurrent.Future v)
                              ;; never an untrusted isDone: host code
                              (fork/trusted-future? v)
                              (.isDone ^java.util.concurrent.Future v))
                     (.put done v true))))
               done)
        :default nil)]))

(defn- fork-values!
  "After the copy section: host `Forkable`/`:fork-fn` processing of the
   unpublished target. Runs host code; holds no lock of the source."
  [^DenseWorld target-world registry-state fork-value done-at-cut]
  (binding [fork/*done-at-cut* done-at-cut]
  (let [target (current-cells target-world)
        logical-n (long (:next-slot registry-state))
        {:keys [handles host-fork-slots managed-fork-slots]}
        (fork-plan target-world registry-state)
        handle? (fn [value]
                  #?(:clj (.containsKey ^IdentityHashMap handles value)
                     :cljs (.has handles value)
                     :cljd (boolean (some #(identical? % value) handles))))
        fork-slot! (fn [slot handles-kept?]
                     (when (< (long slot) logical-n)
                       (let [v (cells-get target slot)]
                         (when-not (identical? absent v)
                           (cells-set! target slot
                                       (if (and handles-kept? (handle? v)) v (fork-value v)))))))]
    (call-with-selected-world
     target-world
     (fn []
       (doseq [slot host-fork-slots] (fork-slot! slot true))
       (doseq [slot managed-fork-slots] (fork-slot! slot false)))))))

(defn fork-world
  "Fork `world`. The copy section excludes the source's slot writers and
   publications (never its evaluations, which may include the caller's own):
   it realizes a primary, copies the cells and the lazy realization caches
   and calls `snapshot-extra` (the namespace environment), so all of them are
   cut at one point. Host fork processing of the unpublished target runs
   afterwards. `in-source` runs a thunk with the source's context bound
   (primary realization reads host objects through it). Returns
   [target-world extra]."
  ([world fork-value snapshot-value snapshot-var-meta]
   (first (fork-world world fork-value snapshot-value snapshot-var-meta
                      (fn [f] (f)) (constantly nil))))
  ([^DenseWorld world fork-value snapshot-value snapshot-var-meta in-source snapshot-extra]
   (assert-not-copying! world :fork)
   (assert-open! world)
   ;; outside the copy section, so a registry change since the last fork
   ;; does not lengthen it (rechecked by identity inside)
   (fork-plan world @(.-registry world))
   (let [target (volatile! nil)]
     (try
       (with-copying
        world
        (fn []
          (let [[target-world registry-state extra done-at-cut]
             (with-copy-section
               world
               (fn []
                 (assert-open! world)
                 (in-source
                  #(call-with-selected-world
                    world true
                    (fn [] (realize-primary! world snapshot-value snapshot-var-meta))))
                 (let [[target-world registry-state done-at-cut] (copy-cells! world)]
                   (vreset! target target-world)
                   ;; Anonymous cache owners participate without reserving a
                   ;; dense slot per lazy node. Their snapshots never invoke
                   ;; deferred computations, block or run user code.
                   (call-with-selected-world
                    target-world
                    (fn []
                      (doseq [owner (world-cache-owners world)]
                        (-fork-world-cache! owner world target-world))))
                   [target-world registry-state (snapshot-extra) done-at-cut])))]
         (when fork-value
           (fork-values! target-world registry-state fork-value done-at-cut))
         [target-world extra])))
       (catch #?(:clj Throwable :cljs :default :cljd Object) error
         (when-let [target-world @target]
           (try
             (retire-world! target-world)
             (catch #?(:clj Throwable :cljs :default :cljd Object) cleanup-error
               (throw (fork-cleanup-failure error cleanup-error target-world nil)))))
         (throw error))))))
