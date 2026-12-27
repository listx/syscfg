#!/usr/bin/env bb
(ns gst
  (:require [babashka.process :refer [shell]]
            [clojure.string :as str]))
(defn assume-unchanged
  "Return those LINES of git ls-files -v that are assume-unchanged files."
  [lines]
  (filter #(re-find #"^[a-z]" %) lines))

(defn section
  "Return LINES under a TITLE in the given 256-color, or nil if there are none."
  [color title lines]
  (when (seq lines)
    (str/join "\n" (cons (format "\n\u001b[1;38;5;%dm-- %s --\u001b[0m"
                                 color title)
                         lines))))

(defn -main []
  (let [git-lines (fn [& args]
                    (->> (apply shell {:out :string} "git" args)
                         :out
                         str/split-lines
                         (remove str/blank?)))
        {:keys [exit out]} (shell {:out :string :err :string :continue true}
                                  "git" "rev-parse" "--show-toplevel" "HEAD")] ;
    (when (zero? exit)
      (shell "git" "-c" "color.status=always" "status")
      (->> [(section 196 "STASH" (git-lines "stash" "list"))
            (section 201 "ASSUME UNCHANGED"
                     (assume-unchanged
                      (git-lines "-C" (first (str/split-lines out))
                                 "ls-files" "-v")))]
           (remove nil?)
           (run! println)))))

(when (= *file* (System/getProperty "babashka.file"))
  (-main))
