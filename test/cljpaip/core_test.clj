(ns cljpaip.core-test
  (:require
   [clojure.test :as t]
   [cljpaip.core :as sut]))

(t/deftest eliza-entrypoint
  (t/is (= "How do you do. Please state your problem.\nPlease go on.\n"
           (with-out-str
             (with-in-str "Hello!\nWhat about the weather?\n"
               (sut/-main "eliza"))))))
