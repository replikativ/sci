(ns sci.impl.fns
  {:no-doc true}
  (:require
   [sci.impl.macros :as macros]
   [sci.impl.lazy-seq :as lazyseq]
   [sci.impl.types :as types]
   [sci.impl.utils :as utils :refer [recur]]
   [sci.impl.world :as world])
  #?(:cljs (:require-macros [sci.impl.fns :refer [context-wrapper
                                                  gen-fn wrap-this-as]]))
  #?@(:cljd []
      :clj [(:import [java.util Collections Map WeakHashMap]
                      [java.lang.ref WeakReference])]))

#?(:cljd nil :clj (set! *warn-on-reflection* true))

#?(:cljs (def this-as-sentinel #js {}))

(def ^:private interpreted-functions
  #?(:cljd (Expando. "sci-interpreted-functions")
     :clj (Collections/synchronizedMap (WeakHashMap.))
     :cljs (js/WeakMap.)))

(defn- function-info [f]
  #?(:cljd (. interpreted-functions "[]" f)
     :clj (.get ^Map interpreted-functions f)
     :cljs (.get interpreted-functions f)))

(defn- register-function! [f info]
  #?(:cljd (. interpreted-functions "[]=" f info)
     :clj (.put ^Map interpreted-functions f info)
     :cljs (.set interpreted-functions f info))
  f)

(defn- metadata-reference [value]
  ;; JVM WeakHashMap can retain a stale entry's value until its next access,
  ;; so metadata must not strongly retain an original closure or its world.
  ;; JS WeakMap and Dart Expando use ephemeron associations instead: these
  ;; metadata thunks are retained only while their function key remains live.
  #?(:cljd (fn [] value)
     :clj (WeakReference. value)
     :cljs (fn [] value)))

(defn- referenced-value [reference]
  (when reference
    #?(:cljd (reference)
       :clj (.get ^WeakReference reference)
       :cljs (reference))))

(defn interpreted-fn
  "Mark an SCI-interpreted function so a public evaluation boundary can bind
  it to the world from which the host obtained it."
  [f shape]
  (register-function! f {:shape shape}))

(defmacro context-wrapper [shape ctx original]
  (let [fixed-clause
        (fn [n]
          (let [args (vec (repeatedly n gensym))]
            `(~args
              (let [selected# (world/active-ctx ~ctx)]
                (contextualize
                 selected#
                 (world/call-with-context
                  selected# (fn [] (~original ~@args))))))))
        fixed-wrapper
        `(fn ~@(map fixed-clause (range 21)))
        variadic-wrapper
        (fn [required]
          (let [args (vec (repeatedly required gensym))
                more (gensym "more")]
            `(fn ~@(map fixed-clause (range required))
                 ([~@args & ~more]
                  (let [selected# (world/active-ctx ~ctx)]
                    (contextualize
                     selected#
                     (world/call-with-context
                      selected# (fn [] (apply ~original ~@args ~more)))))))))]
    `(if-let [required# (:variadic ~shape)]
       (case #?(:cljd required# :clj (int required#) :cljs required#)
         ~@(mapcat (fn [n] [n (variadic-wrapper n)]) (range 21))
         (throw (ex-info "Unsupported interpreted function arity."
                         {:required-arity required#})))
       (if (:fixed-many? ~shape)
         (fn [& args#]
           (let [selected# (world/active-ctx ~ctx)]
             (contextualize
              selected#
              (world/call-with-context
               selected# (fn [] (apply ~original args#))))))
         ~fixed-wrapper))))

(declare contextualize)

(defn- contextualize-function [ctx value info]
  (let [target (:sci.impl/world ctx)]
    (if (and (map? info)
             (identical? target (referenced-value (:world-ref info))))
      value
      (let [original (or (referenced-value (:original-ref info)) value)
            wrapped (with-meta
                      (context-wrapper (:shape info) ctx original)
                      (meta value))]
        (register-function! wrapped
                            {:original-ref (metadata-reference original)
                             :shape (:shape info)
                             ;; JVM WeakHashMap only expunges stale keys on a
                             ;; later access. Its metadata must not keep a
                             ;; discarded world alive while awaiting that.
                             :world-ref (metadata-reference target)})))))

(defn- contextualize-vector [ctx value]
  (let [n (count value)]
    (loop [i 0 out value]
      (if (< i n)
        (let [x (nth value i)
              context-x (contextualize ctx x)]
          (recur (inc i)
                 (if (identical? context-x x) out (assoc out i context-x))))
        out))))

(defn- contextualize-map
  "One pass over maps and records. Only entries with something to bind are
  replaced, so type, metadata, comparator and record fields are kept."
  [ctx value]
  (reduce-kv (fn [m k v]
               (let [context-k (contextualize ctx k)
                     context-v (contextualize ctx v)]
                 (cond
                   (not (identical? context-k k))
                   (-> m (dissoc k) (assoc context-k context-v))

                   (not (identical? context-v v))
                   (assoc m k context-v)

                   :else m)))
             value value))

(defn- contextualize-elements
  "The contextualized elements of `value`, or nil when none of them changed."
  [ctx value]
  (let [changed? (volatile! false)
        elements (mapv (fn [x]
                         (let [context-x (contextualize ctx x)]
                           (when-not (identical? context-x x)
                             (vreset! changed? true))
                           context-x))
                       value)]
    (when @changed? elements)))

(defn contextualize
  "Bind an interpreted function result to `ctx` for direct host invocation.
  Calls made from managed SCI evaluation still select the active related
  descendant in the generated function body.

  Runs on every value that crosses to the host. A collection that contains
  nothing to bind is returned as it is, so the host keeps sharing structure
  with the program's data."
  [ctx value]
  ;; Dart Expando only accepts non-primitive, non-null objects. Generated SCI
  ;; functions are native functions on every target, so this is also a cheap
  ;; guard before consulting any of the weak identity registries.
  (if-not (:sci.impl/world ctx)
    value
    (let [info (when (fn? value) (function-info value))]
      (cond
        info
        (contextualize-function ctx value info)

        ;; Not `satisfies?`: a negative one is slow on the JVM.
        (lazyseq/sequence-data? value)
        (lazyseq/contextualize ctx value contextualize)

        (vector? value)
        (contextualize-vector ctx value)

        (map? value)
        (contextualize-map ctx value)

        (set? value)
        (if-let [elements (contextualize-elements ctx value)]
          (with-meta (into (empty value) elements) (meta value))
          value)

        (list? value)
        (if-let [elements (contextualize-elements ctx value)]
          (with-meta (apply list elements) (meta value))
          value)

        (seq? value)
        (lazyseq/contextualize ctx value contextualize)

        :else value))))

#?(:cljd
   (defmacro wrap-this-as [& body]
     `(do ~@body))
   :default
   (defmacro wrap-this-as [& body]
     (macros/? :clj `(do ~@body)
               :cljs `(do
                        (when ~'this-as-idx
                          (aset ~'invoc-array ~'this-as-idx (~'js* "this")))
                        ~@body))))

;; The interrupt-fn check in the generated fns below uses
;; (when-not (nil? interrupt-fn#) ...) rather than (when (some? interrupt-fn#) ...).
;; It runs on every fn entry / loop recur, so it is hot. nil? inlines to a single
;; reference compare (JVM: clojure.lang.Util/identical, which C2 folds to ==;
;; CLJS: x === null) with no Boolean.FALSE truthiness coercion, because the test is
;; already a primitive boolean. some? and (not (nil? ...)) instead compile to a Var
;; invoke (measured ~2x slower in a JVM microbenchmark of the bare check).
(defmacro gen-fn
  ([n]
   `(gen-fn ~n false))
  ([n disable-arity-checks]
   `(gen-fn ~n ~disable-arity-checks false))
  ([n _disable-arity-checks varargs]
   (letfn [(emit [forkable?]
             (if (zero? n)
               (let [varargs-param (when varargs (gensym))
                     recur-sym (gensym "recur")
                     eval-ctx (if forkable? 'active-ctx 'ctx)
                     invoke-form
                     `(let [~@(when forkable?
                                ['interrupt-fn (list :interrupt-fn 'active-ctx)])
                            ~'invoc-array (when-not (nil? ~'invoc-size)
                                            #?(:cljd (#/(List/filled dynamic) ~'invoc-size nil)
                                               :default (object-array ~'invoc-size)))]
                        (when ~'enclosed->invocation
                          (~'enclosed->invocation ~'enclosed-array ~'invoc-array))
                        (wrap-this-as
                         ~@(when varargs
                             [`(aset ~(with-meta 'invoc-array #?(:cljd {:tag 'List} :default nil)) ~'vararg-idx ~varargs-param)])
                         (loop []
                           (when-not (nil? ~'interrupt-fn) (~'interrupt-fn))
                           (let [ret# (types/eval ~'body ~eval-ctx ~'invoc-array)]
                             (if (identical? ~recur-sym ret#)
                               (recur)
                               ret#)))))
                     invoke-form (if forkable?
                                   `(world/call-with-context
                                     ~'active-ctx (fn [] ~invoke-form))
                                   invoke-form)]
                 `(let [~recur-sym recur
                        ~@(when-not forkable?
                            ['interrupt-fn (list :interrupt-fn 'ctx)])]
                    (fn ~'arity-0 ~(cond-> []
                                     varargs (conj '& varargs-param))
                      ~(if forkable?
                         `(let [~'active-ctx (world/active-ctx ~'ctx)]
                            ~invoke-form)
                         invoke-form))))
               (let [fn-params (vec (repeatedly n gensym))
                     varargs-param (when varargs (gensym))
                     recur-sym (gensym "recur")
                     asets `(do ~@(map (fn [fn-param idx]
                                         `(aset ~(with-meta 'invoc-array
                                                   #?(:cljd {:tag 'List} :default {:tag 'objects}))
                                                ~idx ~fn-param))
                                       fn-params (range)))
                     eval-ctx (if forkable? 'active-ctx 'ctx)
                     invoke-form
                     `(let [~@(when forkable?
                                ['interrupt-fn (list :interrupt-fn 'active-ctx)])
                            ~'invoc-array (when-not (nil? ~'invoc-size)
                                            #?(:cljd (#/(List/filled dynamic) ~'invoc-size nil)
                                               :default (object-array ~'invoc-size)))]
                        (when ~'enclosed->invocation
                          (~'enclosed->invocation ~'enclosed-array ~'invoc-array))
                        ~asets
                        (wrap-this-as
                         ~@(when varargs
                             [`(aset ~(with-meta 'invoc-array #?(:cljd {:tag 'List} :default nil)) ~'vararg-idx ~varargs-param)])
                         (loop []
                           (when-not (nil? ~'interrupt-fn) (~'interrupt-fn))
                           (let [ret# (types/eval ~'body ~eval-ctx ~'invoc-array)]
                             (if (identical? ~recur-sym ret#)
                               (recur)
                               ret#)))))
                     invoke-form (if forkable?
                                   `(world/call-with-context
                                     ~'active-ctx (fn [] ~invoke-form))
                                   invoke-form)]
                 `(let [~recur-sym recur
                        ~@(when-not forkable?
                            ['interrupt-fn (list :interrupt-fn 'ctx)])]
                    (fn ~(symbol (str "arity-" n))
                      ~(cond-> fn-params varargs (conj '& varargs-param))
                      ~(if forkable?
                         `(let [~'active-ctx (world/active-ctx ~'ctx)]
                            ~invoke-form)
                         invoke-form))))))]
     `(if ~'forkable?
        ~(emit true)
        ~(emit false)))))

#_(require '[clojure.pprint :as pprint])
#_(binding [*print-meta* true]
    (pprint/pprint (macroexpand '(gen-run-fn 2))))

#_{:clj-kondo/ignore [:unused-binding]}
(defn fun
  ([#?(:cljd ctx :clj ^clojure.lang.Associative ctx :cljs ctx)
    enclosed-array
    _fn-body
    fn-name
    macro?
    fixed-arity
    enclosed->invocation
    body
    invoc-size
    nsm vararg-idx
    #?(:cljs this-as-idx) forkable?]
   (let [
         f (if vararg-idx
             (case #?(:cljd fixed-arity
                      :clj (int fixed-arity)
                      :cljs fixed-arity)
               0 (gen-fn 0 true true)
               1 (gen-fn 1 true true)
               2 (gen-fn 2 true true)
               3 (gen-fn 3 true true)
               4 (gen-fn 4 true true)
               5 (gen-fn 5 true true)
               6 (gen-fn 6 true true)
               7 (gen-fn 7 true true)
               8 (gen-fn 8 true true)
               9 (gen-fn 9 true true)
               10 (gen-fn 10 true true)
               11 (gen-fn 11 true true)
               12 (gen-fn 12 true true)
               13 (gen-fn 13 true true)
               14 (gen-fn 14 true true)
               15 (gen-fn 15 true true)
               16 (gen-fn 16 true true)
               17 (gen-fn 17 true true)
               18 (gen-fn 18 true true)
               19 (gen-fn 19 true true)
               20 (gen-fn 20 true true))
             (case #?(:cljd fixed-arity
                      :clj (int fixed-arity)
                      :cljs fixed-arity)
               0 (gen-fn 0)
               1 (gen-fn 1)
               2 (gen-fn 2)
               3 (gen-fn 3)
               4 (gen-fn 4)
               5 (gen-fn 5)
               6 (gen-fn 6)
               7 (gen-fn 7)
               8 (gen-fn 8)
               9 (gen-fn 9)
               10 (gen-fn 10)
               11 (gen-fn 11)
               12 (gen-fn 12)
               13 (gen-fn 13)
               14 (gen-fn 14)
               15 (gen-fn 15)
               16 (gen-fn 16)
               17 (gen-fn 17)
               18 (gen-fn 18)
               19 (gen-fn 19)
               20 (gen-fn 20)
               ;; default case for 20+ args (used by loop)
               ;; ClojureDart's `case` emitter expects a `let`-shaped default;
               ;; keeping the mode dispatch inside it also avoids duplicating
               ;; this test on every invocation.
               (if forkable?
                   (let [recur# recur]
                     (fn arity-many [& args]
                       (let [active-ctx (world/active-ctx ctx)]
                         (world/call-with-context
                          active-ctx
                          (fn []
                            (let [interrupt-fn# (:interrupt-fn active-ctx)
                                  invoc-array (when-not (nil? invoc-size)
                                                #?(:cljd (#/(List/filled dynamic) invoc-size nil)
                                                   :default (object-array invoc-size)))]
                              (when enclosed->invocation
                                (enclosed->invocation enclosed-array invoc-array))
                              (loop [args args i 0]
                                (when (< i fixed-arity)
                                  (aset #?(:cljd invoc-array
                                           :clj ^objects invoc-array
                                           :cljs ^objects invoc-array) i (first args))
                                  (recur (next args) (inc i))))
                              (loop []
                                (when-not (nil? interrupt-fn#) (interrupt-fn#))
                                (let [ret (types/eval body active-ctx invoc-array)]
                                  (if (identical? recur# ret)
                                    (recur)
                                    ret)))))))))
                   (let [recur# recur
                         interrupt-fn# (:interrupt-fn ctx)]
                     (fn arity-many [& args]
                       (let [invoc-array (when-not (nil? invoc-size)
                                           #?(:cljd (#/(List/filled dynamic) invoc-size nil)
                                              :default (object-array invoc-size)))]
                         (when enclosed->invocation
                           (enclosed->invocation enclosed-array invoc-array))
                         (loop [args args i 0]
                           (when (< i fixed-arity)
                             (aset #?(:cljd invoc-array
                                      :clj ^objects invoc-array
                                      :cljs ^objects invoc-array) i (first args))
                             (recur (next args) (inc i))))
                         (loop []
                           (when-not (nil? interrupt-fn#) (interrupt-fn#))
                           (let [ret (types/eval body ctx invoc-array)]
                             (if (identical? recur# ret)
                               (recur)
                                    ret)))))))))]
     (if forkable?
       (interpreted-fn f {:variadic (when vararg-idx fixed-arity)
                          :fixed-many? (and (nil? vararg-idx)
                                            (> fixed-arity 20))})
       f))))

(defn multi-arity-dispatch
  "Returns the fn for a multi-arity fn*. fixed-fns is an array of the fixed
  arity fns indexed by arg count, with nil for an arity that does not exist.
  variadic-fn takes every arg count from variadic-min up."
  [fixed-fns variadic-fn variadic-min fn-name macro?]
  (let [fixed-cnt (alength #?(:cljd ^List fixed-fns :default ^objects fixed-fns))
        find-fn (fn [arg-count]
                  (let [f (when (< arg-count fixed-cnt)
                            (aget #?(:cljd ^List fixed-fns :default ^objects fixed-fns) arg-count))]
                    (if (nil? f)
                      (when (and (not (nil? variadic-fn))
                                 (>= arg-count variadic-min))
                        variadic-fn)
                      f)))
        no-arity (fn [& args]
                   (throw (new #?(:cljd Exception
                                  :clj Exception
                                  :cljs js/Error)
                               (let [arg-count (count args)
                                     actual-count (if macro? (- arg-count 2)
                                                      arg-count)]
                                 (str "Cannot call " fn-name " with " actual-count " arguments")))))
        arity-fn (fn [arg-count]
                   (or (find-fn arg-count) no-arity))
        f0 (arity-fn 0)
        f1 (arity-fn 1)
        f2 (arity-fn 2)
        f3 (arity-fn 3)
        f4 (arity-fn 4)]
    (fn multi-arity
      ([] (f0))
      ([a] (f1 a))
      ([a b] (f2 a b))
      ([a b c] (f3 a b c))
      ([a b c d] (f4 a b c d))
      ([a b c d & more]
       (apply (or (find-fn (+ 4 (count more))) no-arity) a b c d more)))))

;;;; Macros

(defn ^{:private true}
  maybe-destructured
  [params body loc]
  (if (every? symbol? params)
    (cons params body)
    (loop [params params
           new-params (with-meta [] (meta params))
           lets []]
      (if params
        (if (symbol? (first params))
          (recur (next params) (conj new-params (first params)) lets)
          (let [gparam (gensym "p__")]
            (recur (next params) (conj new-params gparam)
                   (-> lets (conj (first params)) (conj gparam)))))
        `(~new-params
          ~(with-meta
             `(let ~lets
                ~@body)
             loc))))))

(defn fn**
  [form _env & sigs]
  (let [fn-sym (first form)
        fn-sym-meta (meta fn-sym)
        ;; Preserve :async metadata from fn symbol (for ^:async fn)
        fn*-sym (cond-> (symbol 'fn*)
                  fn-sym-meta
                  (with-meta fn-sym-meta))
        name (if (symbol? (first sigs)) (first sigs) nil)
        sigs (if name (next sigs) sigs)
        sigs (if (vector? (first sigs))
               (list sigs)
               (if (seq? (first sigs))
                 sigs
                 ;; Assume single arity syntax
                 (utils/throw-error-with-location
                  (if (seq sigs)
                    (str "Parameter declaration "
                         (first sigs)
                         " should be a vector")
                    "Parameter declaration missing")
                  form)))
        psig (fn* [sig]
                  ;; Ensure correct type before destructuring sig
                  (when (not (seq? sig))
                    (throw (utils/throw-error-with-location
                            (str "Invalid signature " sig
                                 " should be a list")
                            form)))
                  (let [[params & body] sig
                        _ (when (not (vector? params))
                            (utils/throw-error-with-location
                             (if (seq? (first sigs))
                               (str "Parameter declaration " params
                                    " should be a vector")
                               (str "Invalid signature " sig
                                    " should be a list"))
                             form))
                        conds (when (and (next body) (map? (first body)))
                                (first body))
                        body (if conds (next body) body)
                        conds (or conds (meta params))
                        pre (:pre conds)
                        post (:post conds)
                        body (if post
                               `((let [~'% ~(if (< 1 (count body))
                                              `(do ~@body)
                                              (first body))]
                                   ~@(map (fn* [c] `(assert ~c)) post)
                                   ~'%))
                               body)
                        body (if pre
                               (concat (map (fn* [c] `(assert ~c)) pre)
                                       body)
                               body)]
                    (maybe-destructured params body (meta form))))
        new-sigs (map psig sigs)
        expr (with-meta
               (if name
                 (list* fn*-sym name new-sigs)
                 (cons fn*-sym new-sigs))
               (meta form))]
    expr))

(def
  ^{:private true}
  sigs
  (fn [fdecl]
    #_(assert-valid-fdecl fdecl)
    (let [asig
          (fn [fdecl]
            (let [arglist (first fdecl)
                                        ;elide implicit macro args
                  arglist (if (= '&form (first arglist))
                            (subvec arglist 2 (count arglist))
                            arglist)
                  body (next fdecl)]
              (if (map? (first body))
                (if (next body)
                  (with-meta arglist (conj (if (meta arglist) (meta arglist) {}) (first body)))
                  arglist)
                arglist)))
          #_#_resolve-tag (fn [argvec]
                            (let [m (meta argvec)
                                  ^clojure.lang.Symbol tag (:tag m)]
                              (if (instance? clojure.lang.Symbol tag)
                                (if (clojure.lang.Util/equiv (.indexOf (.getName tag) ".") -1)
                                  (if (clojure.lang.Util/equals nil (clojure.lang.Compiler$HostExpr/maybeSpecialTag tag))
                                    (let [c (clojure.lang.Compiler$HostExpr/maybeClass tag false)]
                                      (if c
                                        (with-meta argvec (assoc m :tag (clojure.lang.Symbol/intern (.getName c))))
                                        argvec))
                                    argvec)
                                  argvec)
                                argvec)))]
      (if (seq? (first fdecl))
        (loop [ret [] fdecls fdecl]
          (if fdecls
            (recur (conj ret (identity #_resolve-tag (asig (first fdecls)))) (next fdecls))
            (seq ret)))
        (list (identity #_resolve-tag (asig fdecl)))))))

(defn defn* [form _ name & fdecl]
  (if (symbol? name)
    nil
    (utils/throw-error-with-location "First argument to defn must be a symbol" form))
  (let [m (if (string? (first fdecl))
            {:doc (first fdecl)}
            {})
        fdecl (if (string? (first fdecl))
                (next fdecl)
                fdecl)
        m (if (map? (first fdecl))
            (conj m (first fdecl))
            m)
        fdecl (if (map? (first fdecl))
                (next fdecl)
                fdecl)
        fdecl (if (vector? (first fdecl))
                (list fdecl)
                fdecl)
        m (if (map? (last fdecl))
            (conj m (last fdecl))
            m)
        fdecl (if (map? (last fdecl))
                (butlast fdecl)
                fdecl)
        ;; deleted sigs here
        ;; _ (prn :fdecl fdecl)
        m (conj {:arglists (list 'quote (sigs fdecl))} m)
        ;; deleted inline here
        name-m (meta name)
        m (conj (if name-m name-m {}) m)
        macro? (:macro name-m)
        async? (:async m)
        expr (cons `fn fdecl)
        expr (list 'def (with-meta name m)
                   (if (or macro? name)
                     (with-meta expr
                       (cond-> {:sci.impl/fn {:macro macro?
                                              :fn-name name}}
                         async? (assoc :async true)))
                     expr))]
    expr))

(defn defmacro*
  [_&form _&env name & args]
  (let [name (vary-meta name assoc :macro true)
        prefix (loop [p (list name) args args]
                 (let [f (first args)]
                   (if (string? f)
                     (recur (cons f p) (next args))
                     (if (map? f)
                       (recur (cons f p) (next args))
                       p))))
        fdecl (loop [fd args]
                (if (string? (first fd))
                  (recur (next fd))
                  (if (map? (first fd))
                    (recur (next fd))
                    fd)))
        fdecl (if (vector? (first fdecl))
                (list fdecl)
                fdecl)
        add-implicit-args (fn [fd]
                            (let [args (first fd)]
                              (cons (vec (cons '&form (cons '&env args))) (next fd))))
        add-args (fn [acc ds]
                   (if (nil? ds)
                     acc
                     (let [d (first ds)]
                       (if (map? d)
                         (conj acc d)
                         (recur (conj acc (add-implicit-args d)) (next ds))))))
        fdecl (seq (add-args [] fdecl))
        decl (loop [p prefix d fdecl]
               (if p
                 (recur (next p) (cons (first p) d))
                 d))]
    (list 'do
          (cons `defn decl)
          (list 'var name))))

;;;; Scratch

(comment)
