(ns gst-test
  (:require [clojure.test :refer [deftest is]]
            [gst :as sut]))
(deftest assume-unchanged
  (is (= ["h marked"] (sut/assume-unchanged ["H normal" "h marked" "S skip"]))))

(deftest section
  (is (nil? (sut/section 196 "STASH" [])))
  (is (= "\n\u001b[1;38;5;196m-- STASH --\u001b[0m\na\nb"
         (sut/section 196 "STASH" ["a" "b"]))))
