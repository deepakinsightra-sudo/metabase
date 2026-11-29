(ns metabase.shadow.hooks
  "shadow-cljs build hooks for the CLJS build."
  (:require
   [cljs.analyzer :as ana]
   [cljs.env :as env]
   [shadow.build.compiler]))

;;; For every `#'foo` / `(var foo)` the CLJS compiler emits `new cljs.core.Var(fn, sym, meta)`, where `meta` is the
;;; full var metadata, including `:ns` symbol that carries the namespace's metadata. All of it is constructed at load
;;; time, and Closure cannot remove it. When the compiler option `:metabase/var-meta-keys` is set to a set of keys,
;;; only those keys are kept. `:ns` is kept as a bare symbol. Builds without the option are unaffected.

(defonce ^:private original-var-meta ana/var-meta)

(defn- trimmed-var-meta
  ([var]
   (trimmed-var-meta var nil))
  ([var expr-env]
   (if-let [keep-keys (some-> env/*compiler* deref (get-in [:options :metabase/var-meta-keys]))]
     (let [m (-> (original-var-meta var nil)
                 (select-keys keep-keys)
                 (cond-> (contains? keep-keys :ns)
                   (assoc :ns (list 'quote (with-meta (:ns var) nil)))))]
       (if expr-env
         (ana/analyze expr-env m)
         m))
     (original-var-meta var expr-env))))

(defn- add-cache-affecting-option!
  "shadow-cljs reuses cached compiled output only when a fixed list of options is unchanged; add `option` to that list."
  [option]
  (alter-var-root #'shadow.build.compiler/cache-affecting-options
                  (fn [paths]
                    (let [path [:compiler-options option]]
                      (cond-> paths
                        (not (some #{path} paths)) (conj path))))))

(defn trim-var-meta
  "Build hook that installs [[trimmed-var-meta]]. It only has an effect in builds that set the `:metabase/var-meta-keys`
  compiler option, and it makes that option invalidate the shadow-cljs cache, so cached output is never stale."
  {:shadow.build/stage :configure}
  [build-state]
  (alter-var-root #'ana/var-meta (constantly trimmed-var-meta))
  (add-cache-affecting-option! :metabase/var-meta-keys)
  build-state)
