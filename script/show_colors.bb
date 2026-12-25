#!/usr/bin/env bb
(ns show-colors
  (:require [clojure.string :as str]))

(defn paint
  "Wrap text in the escape sequences for the given color codes."
  [codes text]
  (str "\u001b[" (str/join ";" codes) "m" text "\u001b[0m"))

(defn label-color
  "The numbered color, black or white, that is readable on top of rgb."
  [[r g b]]
  (if (< (+ (* 0.299 r) (* 0.587 g) (* 0.114 b)) 128) 231 16))

(defn palette-lines []
  (for [start [0 8]
        [label codes] [["text" (fn [n] [38 5 n])]
                       ["bold" (fn [n] [1 38 5 n])]
                       ["background" (fn [n] [48 5 n])]]]
    (str (format "%-11s" label)
         (str/join (for [n (range start (+ start 8))]
                     (paint (codes n) (format "  %2d  " n)))))))

(defn index->rgb
  "The usual red, green, and blue of a numbered color from 16 to 255."
  [n]
  (if (< n 232)
    (let [level [0 95 135 175 215 255]
          i (- n 16)]
      [(level (quot i 36)) (level (mod (quot i 6) 6)) (level (mod i 6))])
    (vec (repeat 3 (+ 8 (* 10 (- n 232)))))))

(defn cell [n]
  (paint [48 5 n 38 5 (label-color (index->rgb n))] (format "%4d" n)))

(defn cube-lines []
  (for [reds [[0 1 2] [3 4 5]]
        green (range 6)]
    (str/join " " (for [red reds]
                    (str/join (for [blue (range 6)]
                                (cell (+ 16 (* 36 red) (* 6 green) blue))))))))

(defn gray-lines []
  (for [row (partition 12 (range 232 256))]
    (str/join (map cell row))))

(defn nearest-index
  "The numbered color from 16 to 255 that is closest to rgb."
  [rgb]
  (apply min-key
         (fn [n] (reduce + (map #(* (- %1 %2) (- %1 %2)) rgb (index->rgb n))))
         (range 16 256)))

(defn hue->rgb
  "The fully saturated color at t, which goes from 0 (red) to 1 (red again)."
  [t]
  (mapv (fn [offset]
          (let [x (mod (+ (* 6 t) offset) 6)]
            (* 255 (max 0 (min 1 (dec (abs (- x 3))))))))
        [0 4 2]))

(defn gradient-lines [width]
  (for [color-at [(fn [t] [(* 255 t) 0 0])
                  (fn [t] [0 (* 255 t) 0])
                  (fn [t] [0 0 (* 255 t)])
                  (fn [t] [(* 255 t) (* 255 t) (* 255 t)])
                  hue->rgb]
        :let [colors (for [i (range width)]
                       (mapv #(Math/round (double %))
                             (color-at (/ i (dec width)))))]
        codes [(fn [rgb] (into [48 2] rgb))
               (fn [rgb] [48 5 (nearest-index rgb)])]]
    (str/join (map #(paint (codes %) " ") colors))))

(defn report []
  (str/join "\n"
            (concat ["Palette (0-15): should match the theme"]
                    (palette-lines)
                    ["" "Color cube (16-231)"]
                    (cube-lines)
                    ["" "Grays (232-255)"]
                    (gray-lines)
                    ["" (str "Gradients: 24-bit above, nearest of the 256"
                             " colors below")]
                    (gradient-lines 72)
                    ["If both halves of a gradient have the same steps, 24-bit color isn't working."])))

(when (= *file* (System/getProperty "babashka.file"))
  (println (report)))
