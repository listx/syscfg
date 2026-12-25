(ns show-colors-test
  (:require [clojure.test :refer [deftest is]]
            [show-colors :as sut]))
(deftest index->rgb
  (is (= [0 0 0] (sut/index->rgb 16)))
  (is (= [255 0 0] (sut/index->rgb 196)))
  (is (= [95 135 175] (sut/index->rgb 67)))
  (is (= [255 255 255] (sut/index->rgb 231)))
  (is (= [8 8 8] (sut/index->rgb 232)))
  (is (= [238 238 238] (sut/index->rgb 255))))

(deftest label-color
  (is (= 231 (sut/label-color [0 0 255])))
  (is (= 16 (sut/label-color [0 255 0]))))

(deftest all-colors-shown
  (is (= (range 16 256)
         (->> (concat (sut/cube-lines) (sut/gray-lines))
              (mapcat #(re-seq #"\[48;5;(\d+)" %))
              (map (comp parse-long second))
              sort))))

(deftest hue->rgb
  (is (= [255 0 0] (sut/hue->rgb 0) (sut/hue->rgb 1)))
  (is (= [255 255 0] (sut/hue->rgb 1/6)))
  (is (= [0 255 0] (sut/hue->rgb 1/3)))
  (is (= [0 0 255] (sut/hue->rgb 2/3))))

(deftest nearest-index
  (is (= 196 (sut/nearest-index [250 3 3])))
  (is (= 232 (sut/nearest-index [9 8 8]))))
