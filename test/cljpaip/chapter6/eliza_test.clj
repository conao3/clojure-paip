(ns cljpaip.chapter6.eliza-test
  (:require
   [clojure.test :as t]
   [cljpaip.chapter6.eliza :as sut]))

(t/deftest rule-responses
  (t/is (nil? (sut/use-eliza-rules '(some unrelated words))))
  (t/is (= '(Do you often feel (tired) ?)
           (sut/use-eliza-rules '(I feel tired)))))

(t/deftest form-interaction
  (t/is (= "" (with-out-str (with-in-str "" (sut/eliza)))))
  (t/is (= "(How do you do. Please state your problem.)\n()\n"
           (with-out-str (with-in-str "(hello there)\n(unmatched)" (sut/eliza))))))

(t/deftest text-responses
  (t/is (= "How do you do. Please state your problem." (sut/reply "HELLO, there!")))
  (t/is (= "What other feelings do you have?" (sut/reply "I FELT hopeful.")))
  (t/is (= "Please go on." (sut/reply "What about the weather?")))
  (t/is (= "Please go on." (sut/reply ""))))
