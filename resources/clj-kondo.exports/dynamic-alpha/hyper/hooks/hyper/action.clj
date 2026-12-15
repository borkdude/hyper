(ns hooks.hyper.action
  "clj-kondo hook for the hyper.core/action macro.

   Its sole job is to steer users off the deprecated `:when` guard: when an
   action's leading options map carries `:when`, it registers a warning
   pointing at the `h/expr` composition instead.  The call node is returned
   unchanged, so clj-kondo's normal analysis (and the client-param
   `:unresolved-symbol` excludes in config.edn) still applies to the body."
  (:require [clj-kondo.hooks-api :as api]))

(def ^:private opt-keys #{:when :as :upload :key :let})

(defn- opts-node
  "The leading options map of an `action` call — a map node whose keys include
   at least one recognized option — or nil."
  [args]
  (let [m (first args)]
    (when (and m (api/map-node? m))
      (let [ks (->> (partition 2 (:children m))
                    (map first)
                    (filter api/keyword-node?)
                    (map api/sexpr)
                    set)]
        (when (seq (filter opt-keys ks))
          m)))))

(defn- when-key-node
  "The `:when` keyword key node inside the options map, or nil."
  [opts]
  (some (fn [[k _v]]
          (when (and (api/keyword-node? k) (= :when (api/sexpr k)))
            k))
        (partition 2 (:children opts))))

(defn- let-entry
  "The [key value] pair of the `:let` option inside the options map, or nil."
  [opts]
  (some (fn [[k v :as entry]]
          (when (and (api/keyword-node? k) (= :let (api/sexpr k)))
            entry))
        (partition 2 (:children opts))))

(defn- rewrite-let
  "Rewrites `(action {:let [a x]} body)` to
   `(action {} (let [a (hyper.core/expr x)] body))`."
  [node head opts body]
  (if-let [[_ bindings :as entry] (let-entry opts)]
    (let [opts' (api/map-node (mapcat identity (remove #{entry} (partition 2 (:children opts)))))
          pairs (partition 2 (:children bindings))
          let-v (api/vector-node
                  (mapcat (fn [[sym v]]
                            [sym (with-meta (api/list-node [(api/token-node 'hyper.core/expr) v])
                                   (meta v))])
                          pairs))]
      (with-meta (api/list-node [head opts'
                                 (api/list-node (list* (api/token-node 'let) let-v body))])
        (meta node)))
    node))

(defn action
  "Warn on the deprecated `action :when` guard.
   Rewrite `:let` bindings into a `let` whose values are `hyper.core/expr`
   forms."
  [{:keys [node]}]
  (let [[head & args] (:children node)
        opts          (opts-node args)]
    (when-let [k (and opts (when-key-node opts))]
      (api/reg-finding!
        (assoc (meta k)
               :level   :warning
               :message (str "action :when is deprecated — gate the action with h/expr instead: "
                             "(h/expr (when <cond> (h/action ...))). "
                             "Client-param symbols like $key/$value work inside h/expr.")
               :type    :hyper.action/deprecated-when)))
    {:node (if opts (rewrite-let node head opts (rest args)) node)}))
