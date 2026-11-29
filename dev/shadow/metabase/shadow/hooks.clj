(ns metabase.shadow.hooks
  "shadow-cljs build hooks for the CLJS build."
  (:require
   [cljs.compiler :as comp]
   [cljs.env :as env]
   [clojure.string :as str]
   [shadow.build.compiler])
  (:import
   (com.google.javascript.jscomp AbstractCompiler CompilerOptions CompilerPass CustomPassExecutionTime)
   (com.google.javascript.rhino Node)))

(defn- add-cache-affecting-option!
  "shadow-cljs reuses cached compiled output only when a fixed list of options is unchanged; add `option` to that list."
  [option]
  (alter-var-root #'shadow.build.compiler/cache-affecting-options
                  (fn [paths]
                    (let [path [:compiler-options option]]
                      (cond-> paths
                        (not (some #{path} paths)) (conj path))))))

;;; The CLJS compiler builds every collection literal anew wherever it appears in the source. Some malli schema
;;; literals are very common, e.g. `{:optional true}`. The compiler option `:metabase/shared-literals` lists such
;;; literals, each of them gets defined once as a global var `metabase$shared_literal$<index>` at the end of
;;; `cljs/core.cljs`, and every literal in the source equal to one of them is emitted as a reference to that var.

(defn- shared-literal-var [index]
  (str "metabase$shared_literal$" index))

(defn- shared-literal-index
  "Index of `x` in the `:metabase/shared-literals` option, or nil."
  [x]
  (let [literals (some-> env/*compiler* deref (get-in [:options :metabase/shared-literals]))
        index    (.indexOf ^java.util.List (vec literals) x)]
    (when-not (neg? index)
      index)))

(defonce ^:private original-emit-map (get-method comp/emit* :map))
(defonce ^:private original-emit-vector (get-method comp/emit* :vector))

(defn- emit-shared-or
  "Emits the map or vector literal `ast` as a reference to its shared var if it is one of the shared literals,
  otherwise with `original-emit`. (Quoted literals are emitted elsewhere and are left alone, they are rare.)"
  [original-emit {:keys [env form] :as ast}]
  (if-let [index (shared-literal-index form)]
    (comp/emit-wrap env (comp/emits (shared-literal-var index)))
    (original-emit ast)))

(defn- literal->js
  "JS code that builds the CLJS value `x`. Supports keywords, strings, numbers, booleans, nil, vectors and small maps."
  [x]
  (let [items (fn [xs] (str/join ", " (map literal->js xs)))]
    (cond
      (keyword? x) (str "cljs.core.keyword(" (if-let [ns (namespace x)] (pr-str ns) "null") ", " (pr-str (name x)) ")")
      (string? x)  (pr-str x)
      (or (number? x) (boolean? x)) (str x)
      (nil? x)     "null"
      (vector? x)  (str "cljs.core.PersistentVector.fromArray([" (items x) "], true)")
      (and (map? x) (<= (count x) 8))
      (str "cljs.core.PersistentArrayMap.fromArray([" (items (mapcat identity x)) "], true, false)")
      :else        (throw (ex-info (str "Unsupported shared literal: " (pr-str x)) {:literal x})))))

(defn- add-define-shared-literals-pass [^AbstractCompiler compiler ^CompilerOptions closure-opts state]
  (let [code (str/join (map-indexed (fn [i literal]
                                      (str "var " (shared-literal-var i) " = " (literal->js literal) ";\n"))
                                    (get-in state [:compiler-options :metabase/shared-literals])))]
    (.addCustomPass
     closure-opts CustomPassExecutionTime/BEFORE_CHECKS
     (reify CompilerPass
       (process [_ _externs root]
         (let [^Node core (or (some (fn [^Node script]
                                      (when (= "cljs/core.cljs" (.getSourceFileName script)) script))
                                    (.children root))
                              (throw (ex-info "cljs/core.cljs not found" {})))
               ^Node defs (.parseSyntheticCode compiler "metabase-shared-literals.js" code)]
           (doseq [^Node child (vec (.children defs))]
             (.addChildToBack core (.srcrefTree (.detach child) core)))
           (.reportChangeToEnclosingScope compiler (.getLastChild core))))))))

(defn share-literals
  "Build hook that makes builds with the `:metabase/shared-literals` compiler option emit those literals as references
  to vars defined once, and makes the option invalidate the shadow-cljs cache. The vars are defined by a Closure pass,
  so set the option only for release builds."
  {:shadow.build/stage :configure}
  [build-state]
  (defmethod comp/emit* :map [ast] (emit-shared-or original-emit-map ast))
  (defmethod comp/emit* :vector [ast] (emit-shared-or original-emit-vector ast))
  (add-cache-affecting-option! :metabase/shared-literals)
  (cond-> build-state
    (and (= :release (:shadow.build/mode build-state))
         (seq (get-in build-state [:compiler-options :metabase/shared-literals])))
    (update-in [:compiler-options :closure-configurators] (fnil conj []) add-define-shared-literals-pass)))
