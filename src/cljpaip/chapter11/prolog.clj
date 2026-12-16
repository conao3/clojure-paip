(ns cljpaip.chapter11.prolog
  (:require
   [clojure.string :as str]
   [clojure.walk :as walk]
   [cljpaip.chapter6.pat-match :refer [variable?]]
   [cljpaip.chapter11.unify :refer [cdr unify subst-bindings]]))

(declare prove-all show-prolog-vars)

(defonce db-predicates (atom #{}))
(defonce db-clauses (atom nil))

(defn replace-?-vars [exp]
  (walk/prewalk (fn [node]
                  (if (= node '?)
                    (with-meta (gensym "?") {::anonymous true})
                    node))
                exp))

(defn add-clause [clause]
  (let [clause (replace-?-vars clause)
        pred (ffirst clause)]
    (swap! db-predicates conj pred)
    (swap! db-clauses update pred conj clause)
    pred))

(defn clear-db []
  (reset! db-predicates #{})
  (reset! db-clauses nil))

(defn non-anon-variable-p [x]
  (and (variable? x) (not= x '?) (not (::anonymous (meta x)))))

(defn unique-find-anywhere-if [predicate tree]
  (let [seen (volatile! #{})
        results (volatile! [])]
    (walk/postwalk (fn [node]
                     (when (and (predicate node) (not (contains? @seen node)))
                       (vswap! seen conj node)
                       (vswap! results conj node))
                     node)
                   tree)
    @results))

(defn variables-in [exp]
  (unique-find-anywhere-if non-anon-variable-p exp))

(defn rename-variables [x]
  (let [renames (into {}
                      (map (fn [v] [v (with-meta (gensym (str v)) (meta v))]))
                      (unique-find-anywhere-if variable? x))]
    (walk/postwalk-replace renames x)))

(defn prove [goal bindings other-goals]
  (let [pred (first goal)
        clauses (get @db-clauses pred)]
    (cond
      (= pred ::show-prolog-vars)
      (show-prolog-vars (rest goal) bindings other-goals)

      (or (sequential? clauses) (nil? clauses))
      (some (fn [clause]
              (let [new-clause (rename-variables clause)]
                (prove-all
                 (concat (rest new-clause) other-goals)
                 (unify goal (first new-clause) bindings))))
            clauses)

      :else (clauses (cdr goal) bindings other-goals))))

(defn prove-all [goals bindings]
  (when bindings
    (if (or (nil? goals) (empty? goals))
      bindings
      (prove (first goals) bindings (cdr goals)))))

(defn continue? []
  (let [line (some-> (read-line) str/trim)]
    (cond
      (= line ";") true
      (or (nil? line) (= line ".")) nil
      (empty? line) (recur)
      :else (do (println "Type ; to see more or . to stop.")
                (recur)))))

(defn show-prolog-vars [vars bindings other-goals]
  (if (empty? vars)
    (println "Yes")
    (doseq [var vars]
      (println (str var " = " (subst-bindings bindings var)))))
  (when-not (continue?)
    (prove-all other-goals bindings)))

(defn top-level-prove [goals]
  (let [goals (replace-?-vars goals)
        display (cons ::show-prolog-vars (variables-in goals))]
    (when-not (prove-all (concat goals [display]) {})
      (println "No.")))
  nil)

(defmacro <- [& clause]
  `(add-clause '~clause))

(defmacro ?- [& goals]
  `(top-level-prove '~goals))
