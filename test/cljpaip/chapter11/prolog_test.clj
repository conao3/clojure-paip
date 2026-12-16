(ns cljpaip.chapter11.prolog-test
  (:require
   [clojure.string :as str]
   [clojure.test :as t]
   [cljpaip.chapter11.prolog :as sut]))

(defn lines [& args]
  (str (str/join "\n" args) "\n"))

(t/use-fixtures :each
  (fn [test]
    (sut/clear-db)
    (try
      (test)
      (finally
        (sut/clear-db)))))

(defn without-gensym-suffixes [output]
  (str/replace output #"(\?[a-z]+)\d+" "$1"))

(t/deftest recursive-rules
  (sut/<- (member ?item (?x . ?rest)) (member ?item ?rest))
  (sut/<- (member ?item (?item . ?rest)))
  (sut/<- (length () 0))
  (sut/<- (length (?x . ?y) (1 + ?n)) (length ?y ?n))

  (t/is (= (lines "Yes" "No.")
           (with-out-str
             (with-in-str ";"
               (sut/?- (member 2 (1 2 3)))))))

  (t/is (= (lines "?list = (2 . ?rest)"
                  "?list = (?x . (2 . ?rest))"
                  "?list = (?x . (?x . (2 . ?rest)))")
           (without-gensym-suffixes
            (with-out-str
              (with-in-str (lines ";" ";" ".")
                (sut/?- (member 2 ?list)))))))

  (t/is (= (lines "?item = ?item"
                  "?list = (?item . ?rest)"
                  "?item = ?item"
                  "?list = (?x . (?item . ?rest))"
                  "?item = ?item"
                  "?list = (?x . (?x . (?item . ?rest)))")
           (without-gensym-suffixes
            (with-out-str
              (with-in-str (lines ";" ";" ".")
                (sut/?- (member ?item ?list)))))))

  (t/is (= (lines "?n = (1 + (1 + (1 + (1 + 0))))" "No.")
           (with-out-str
             (with-in-str (lines ";")
               (sut/?- (length (a b c d) ?n))))))

  (t/is (= (lines "?list = (?x . (?x . ()))" "No.")
           (without-gensym-suffixes
            (with-out-str
              (with-in-str (lines ";")
                (sut/?- (length ?list (1 + (1 + 0))))))))))

(t/deftest interactive-queries
  (sut/<- (pair a b))
  (sut/<- (pair c d))
  (t/is (= (lines "?x = c" "?x = a" "No.")
           (with-out-str
             (with-in-str (lines ";" " ; ")
               (sut/?- (pair ?x ?))))))
  (t/is (= (lines "?x = c" "?y = d")
           (with-out-str
             (with-in-str ""
               (sut/?- (pair ?x ?y))))))
  (t/is (= (lines "Type ; to see more or . to stop." "No.")
           (with-out-str
             (with-in-str (lines "next" ";")
               (sut/continue?)
               (sut/?- (unknown)))))))

(t/deftest anonymous-variables
  (sut/<- (pair a b))
  (sut/<- (wild ? ?))
  (t/is (= (lines "Yes")
           (with-out-str
             (with-in-str "."
               (sut/?- (pair ? ?) (wild 1 2) (wild 3 4))))))
  (t/is (= (lines "No.")
           (with-out-str
             (with-in-str ""
               (sut/?- (pair ?same ?same))))))
  (t/is (= '[?z ?x ?y]
           (sut/variables-in (sut/replace-?-vars '((demo ?z [?x ? ?y ?x])))))))
