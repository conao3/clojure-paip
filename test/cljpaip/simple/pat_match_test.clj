(ns cljpaip.simple.pat-match-test
  (:require
   [clojure.test :as t]
   [cljpaip.simple.pat-match :as sut]))

(t/deftest test-literal-match
  (t/is (= 1 1))
  (t/is (= {} (sut/pat-match 42 42)))
  (t/is (nil? (sut/pat-match 42 43)))
  (t/is (= '{?x 42} (sut/pat-match '?x 42))))

(t/deftest test-sequential-pattern-match
  (t/is (= {} (sut/pat-match [42 43] [42 43])))
  (t/is (= '{?x 42} (sut/pat-match '[?x 43] [42 43])))
  (t/is (nil? (sut/pat-match '[?x 43] [42 44])))
  (t/is (= '{?x 42} (sut/pat-match '[[?x] 43] [[42] 43]))))

(t/deftest sequence-boundaries
  (t/is (nil? (sut/pat-match [] [nil])))
  (t/is (nil? (sut/pat-match '[?x] [])))
  (t/is (= '{?x nil} (sut/pat-match '[?x] [nil])))
  (t/is (= {"?x" false} (sut/pat-match '["?x" "?x"] [false false])))
  (t/is (= '{?x 1 ?xs (2 3)} (sut/pat-match '(?x . ?xs) '(1 2 3)))))
