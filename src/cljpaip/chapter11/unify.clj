(ns cljpaip.chapter11.unify
  (:require
   [cljpaip.chapter6.pat-match :refer [variable?]]))

(def ^:dynamic *occurs-check*
  "Should we do the occurs check?"
  true)

(declare unify)

(defn cdr
  "commonlisp like cdr
  care about notation of cons-cell.

  nil => nil
  (a) => nil
  (a . nil) => nil
  (a . ?x) => ?x"
  [v]
  (let [r (next v)]
    (cond-> r
      (and (seq? r) (= '. (first r)))
      ((fn [a]
         (when (not= 2 (count a))
           (throw (ex-info "exact 1 element after `.'" {})))
         (second a))))))

(defn subst-bindings
  "Apply bindings recursively, leaving a variable in place when a cycle revisits it."
  [bindings x]
  (letfn [(substitute [term visiting]
            (cond
              (and (variable? term) (contains? bindings term))
              (if (contains? visiting term)
                term
                (substitute (get bindings term) (conj visiting term)))
              (vector? term) (mapv #(substitute % visiting) term)
              (sequential? term) (apply list (map #(substitute % visiting) term))
              :else term))]
    (when bindings
      (if (empty? bindings)
        x
        (substitute x #{})))))

(defn occur? [sym x bindings]
  (cond
    (nil? x) false
    (= sym x) true
    (and (variable? x) (find bindings x)) (occur? sym (get bindings x) bindings)
    (sequential? x) (or (occur? sym (first x) bindings)
                        (occur? sym (cdr x) bindings))))

(defn unify-variable [sym x bindings]
  (cond
    (find bindings sym) (unify (get bindings sym) x bindings)
    (and (variable? x) (find bindings x)) (unify sym (get bindings x) bindings)
    (and *occurs-check* (occur? sym x bindings)) nil
    :else (assoc bindings sym x)))

(defn unify
  ([x y]
   (unify x y {}))
  ([x y bindings]
   (cond
     (nil? bindings) nil
     (= x y) bindings
     (or (and (nil? x) (= [] y))
         (and (nil? y) (= [] x)))
     bindings
     (variable? x) (unify-variable x y bindings)
     (variable? y) (unify-variable y x bindings)
     (and (sequential? x) (sequential? y) (seq x) (seq y))
     (recur (cdr x) (cdr y)
            (unify (first x) (first y) bindings)))))

(defn unifier [x y]
  (subst-bindings (unify x y) x))
