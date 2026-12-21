(ns hyper.client
  "Client blocks: Squint definitions that `hyper.core/client` compiles at
   macro-expansion time and the page defines on `window.hyper_fns` before
   Datastar loads, so expressions and components can use them."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [squint.compiler :as squint]))

(defonce ^{:doc "Registered client blocks, in page order: [{:ns :names :js :core-vars}]."}
  registry*
  (atom []))

(defn js-name
  "Returns the property name on `window.hyper_fns` for the qualified symbol sym."
  [sym]
  (str (munge (str/replace (namespace sym) "." "_")) "__" (munge (name sym))))

(defn ref-symbol
  "Returns js/hyper_fns.<name> if sym resolves to a Var that a client block
   defined, or nil otherwise."
  [sym]
  (when (symbol? sym)
    (when-let [v (try (resolve sym) (catch Exception _ nil))]
      (when-let [js-name (:hyper/client (meta v))]
        (symbol "js" (str "hyper_fns." js-name))))))

(defn rewrite-refs
  "Returns form with each symbol that refers to a client definition replaced
   by its js/hyper_fns.<name> symbol.
   own is the set of symbols to leave alone."
  [own form]
  (walk/postwalk (fn [x]
                   (or (when-not (contains? own x) (ref-symbol x))
                       x))
                 form))

(defn defined-names
  "Returns the symbols that the top-level def and defn forms define."
  [forms]
  (vec (keep (fn [form]
               (when (and (seq? form)
                          (contains? '#{def defn defn- defonce} (first form))
                          (symbol? (second form)))
                 (second form)))
             forms)))

(defn compile-block
  "Returns {:js ... :used-core-vars ...} for the Squint forms of a block in
   the namespace named ns-str.
   names is the result of defined-names for forms."
  [ns-str names forms]
  (let [forms (rewrite-refs (set names) forms)
        {:keys [body used-core-vars]}
        (squint/compile* (str/join "\n" (map pr-str forms))
                         {:elide-imports true
                          :elide-exports true
                          :core-alias    "hyper_sc"})]
    {:js             (str "(() => {\n" (str/trim body) "\n"
                          (str/join (map (fn [n]
                                           (str "window.hyper_fns." (js-name (symbol ns-str (str n)))
                                                " = " (munge (str n)) ";\n"))
                                         names))
                          "})();\n")
     :used-core-vars used-core-vars}))

(defn register!
  "Puts a compiled block in the registry.
   A block of the same namespace that defines one of names is replaced."
  [ns-str names js core-vars]
  (let [block   {:ns ns-str :names (set names) :js js :core-vars core-vars}
        stale?  (fn [b] (and (= ns-str (:ns b)) (some (:names b) names)))]
    (swap! registry*
           (fn [blocks]
             (if (some stale? blocks)
               (let [[before [_ & after]] (split-with (complement stale?) blocks)]
                 (vec (concat before [block] (remove stale? after))))
               (conj blocks block))))
    nil))

(defn stub
  "Returns the JVM value of the client definition sym, a function that throws."
  [sym]
  (fn [& _]
    (throw (ex-info (str sym " is client code. Use it in an expression or a component.")
                    {:client sym}))))

(defn core-vars
  "Returns the munged squint core names that the registered blocks use."
  []
  (into #{} (mapcat :core-vars) @registry*))

(defn script
  "Returns the JS that runs every registered block, or nil if none is
   registered."
  []
  (when-let [blocks (seq @registry*)]
    (str/replace
     (str "window.hyper_fns = window.hyper_fns || {};\n"
          (str/join (map :js blocks)))
     "</" "<\\/")))
