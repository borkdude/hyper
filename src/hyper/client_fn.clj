(ns hyper.client-fn
  "Client functions: Squint functions that `defn-client` compiles at
   macro-expansion time and the page defines on `window.hyper_fns` before
   Datastar loads, so expressions can call them."
  (:require [clojure.string :as str]
            [squint.compiler :as squint]))

(defonce ^{:doc "Registry of client functions: JS name -> {:js ... :core-vars ...}."}
  registry*
  (atom (sorted-map)))

(defn js-name
  "Returns the property name on `window.hyper_fns` for the qualified symbol sym."
  [sym]
  (str (munge (str/replace (namespace sym) "." "_")) "__" (munge (name sym))))

(defn compile-fn
  "Returns {:js ... :used-core-vars ...} for the Squint form (fn name args & body)."
  [form]
  (let [{:keys [body used-core-vars]}
        (squint/compile* (pr-str form)
                         {:elide-imports true
                          :elide-exports true
                          :top-level     false
                          :context       :expr
                          :core-alias    "hyper_sc"})]
    {:js             (str/replace (str/trim body) #";$" "")
     :used-core-vars used-core-vars}))

(defn register!
  "Puts the compiled function js under name in the registry.
   Returns name."
  [name js core-vars]
  (swap! registry* assoc name {:js js :core-vars core-vars})
  name)

(defn core-vars
  "Returns the munged squint core names that the registered functions use."
  []
  (into #{} (mapcat :core-vars) (vals @registry*)))

(defn script
  "Returns the JS that defines every registered function on window.hyper_fns,
   or nil if none is registered."
  []
  (when-let [fns (seq @registry*)]
    (str/replace
     (str "window.hyper_fns = window.hyper_fns || {};\n"
          (str/join (map (fn [[name {:keys [js]}]]
                           (str "window.hyper_fns." name " = " js ";\n"))
                         fns)))
     "</" "<\\/")))
