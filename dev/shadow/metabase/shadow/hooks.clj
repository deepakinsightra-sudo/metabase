(ns metabase.shadow.hooks
  "shadow-cljs build hooks for the CLJS build."
  (:require
   [cljs.compiler :as comp]
   [cljs.env :as env]
   [shadow.build.compiler]))

(defn- add-cache-affecting-option!
  "shadow-cljs reuses cached compiled output only when a fixed list of options is unchanged; add `option` to that list."
  [option]
  (alter-var-root #'shadow.build.compiler/cache-affecting-options
                  (fn [paths]
                    (let [path [:compiler-options option]]
                      (cond-> paths
                        (not (some #{path} paths)) (conj path))))))

;;; The compiler emits every vector literal with fewer than 32 items as
;;; `new cljs.core.PersistentVector(null, 3, 5, cljs.core.PersistentVector.EMPTY_NODE, [a, b, c], null)`, which is
;;; about 35 bytes around the items even after Closure renames everything. Longer vectors already use
;;; `cljs.core.PersistentVector.fromArray([...], true)`, which for fewer than 32 items builds exactly the same object
;;; (`true` means the fresh array is used as-is, without a copy). When the compiler option
;;; `:metabase/compact-vector-literals` is true, all non-empty vector literals, including quoted constants, use
;;; `fromArray`. The cost at runtime is one extra function call and length check per literal.

(defonce ^:private original-emit-vector comp/emit-vector)

(defn- compact-emit-vector [items comma-sep]
  (if (and (seq items)
           (some-> env/*compiler* deref (get-in [:options :metabase/compact-vector-literals])))
    (comp/emits "cljs.core.PersistentVector.fromArray([" (comma-sep items) "], true)")
    (original-emit-vector items comma-sep)))

(defn compact-vector-literals
  "Build hook that installs [[compact-emit-vector]]. It only has an effect in builds that set the
  `:metabase/compact-vector-literals` compiler option, and it makes that option invalidate the shadow-cljs cache."
  {:shadow.build/stage :configure}
  [build-state]
  (alter-var-root #'comp/emit-vector (constantly compact-emit-vector))
  (add-cache-affecting-option! :metabase/compact-vector-literals)
  build-state)
