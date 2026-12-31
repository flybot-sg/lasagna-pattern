(ns sg.flybot.lasagna.pattern.util
  "Pure utility functions and macros with no domain knowledge."
  #?(:cljs (:require-macros [sg.flybot.lasagna.pattern.util])))

(defn variable?
  "Check if x is a ?-prefixed pattern variable symbol."
  {:examples
     {['?x] true ['?_] true ['?x*] true ['x] false [:foo] false ["?x"] false}}
  [x]
  (and (symbol? x) (= \? (first (name x)))))

(defn contains-variables?
  "Check if x is or contains any ?-prefixed pattern variable symbol.
   Walks maps, vectors, lists, and sets."
  {:examples {;; contains-variables? — bare variable
              ['?x] true
              ;; contains-variables? — map with variables
              ['{:title ?t}] true
              ;; contains-variables? — nested vector with variables
              ['{:tags [?first ?rest*]}] true
              ;; contains-variables? — extended variable form
              ['(?t :when string?)] true
              ;; contains-variables? — literal data (no variables)
              ['{:title "New"}] nil
              ;; contains-variables? — nil and scalars
              [nil] false
              [42] false}}
  [x]
  (cond (variable? x) true
        (map? x) (some (fn [[k v]]
                         (or (contains-variables? k) (contains-variables? v)))
                       x)
        (coll? x) (some contains-variables? x)
        :else false))

(defn regex?
  "Returns true if x is a regex pattern"
  [x]
  #?(:clj (instance? java.util.regex.Pattern x)
     :cljr (instance? System.Text.RegularExpressions.Regex x)
     :cljs (regexp? x)))

(defmacro vars->
  "Create a fn that destructures vars map.
   (vars-> [sym child] (mvar sym child))
   expands to:
   (fn [vars] (let [sym (get vars 'sym) child (get vars 'child)] (mvar sym child)))"
  [bindings & body]
  (let [vars-sym (gensym "vars")]
    `(fn [~vars-sym]
       (let [~@(mapcat (fn [sym] [sym `(get ~vars-sym '~sym)]) bindings)]
         ~@body))))
