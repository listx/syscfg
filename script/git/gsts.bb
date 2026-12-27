#!/usr/bin/env bb
(ns gsts
  (:require [babashka.process :refer [shell]]
            [clojure.string :as str]))
(defn parse-status
  "Parse the output of git status --porcelain=v2 --branch --show-stash."
  [output]
  (let [lines (str/split-lines output)
        header (fn [k] (some #(second (re-find (re-pattern (str "^# " k " (.*)")) %))
                             lines))
        changes (keep #(re-find #"^[12u] (.)(.)" %) lines)
        [ahead behind] (some->> (header "branch.ab") (re-seq #"\d+") (map parse-long))]
    {:branch (header "branch.head")
     :staged? (boolean (some (fn [[_ x _]] (not= "." x)) changes))
     :unstaged? (boolean (some (fn [[_ _ y]] (not= "." y)) changes))
     :untracked (count (filter #(str/starts-with? % "? ") lines))
     :stashed (or (some-> (header "stash") parse-long) 0)
     :ahead ahead
     :behind behind}))

(defn segments [{:keys [hash branch staged? unstaged? untracked stashed
                        assume-unchanged ahead behind]}]
  (let [digit (fn [color n]
                (cond (zero? n) "-"
                      (< 9 n) [color "!"]
                      :else [color (str n)]))]
    (remove nil?
            [(str hash ":")
             (cond (and staged? unstaged?) [208 "X"]
                   unstaged? ["green" "C"]
                   staged? ["magenta" "S"]
                   :else "-")
             (digit "yellow" untracked)
             (digit 196 stashed)
             (digit 201 assume-unchanged)
             (when (not= "(detached)" branch) (str ":" branch)) ;
             (when (and ahead (pos? ahead)) ["green" "\u25b2"])
             (when (and behind (pos? behind)) ["red" "\u25bc"])
             (when (= 0 ahead behind) ["default" "\u25cf"])])))

(def ansi-colors
  {"red" 31 "green" 32 "yellow" 33 "magenta" 35 "default" 39})

(defn render-ansi [segment]
  (if (string? segment)
    segment
    (let [[color text] segment]
      (format "\u001b[1;%sm%s\u001b[0m"
              (or (ansi-colors color) (str "38;5;" color))
              text))))

(defn render-prompt [segment]
  (if (string? segment)
    (str/replace segment "%" "%%")
    (let [[color text] segment]
      (format "%%B%%F{%s}%s%%b%%f" color text))))

(defn state
  "Return the state of the repository at DIR, or nil if there's none to show."
  [dir]
  (let [git (fn [& args]
              (let [{:keys [exit out]}
                    (apply shell {:out :string :err :string :continue true}
                           "git" "-C" dir args)]
                (when (zero? exit) out)))]
    (when-let [out (git "rev-parse" "--show-toplevel" "--short" "HEAD")]
      (let [[root hash] (str/split-lines out)]
        (assoc (parse-status (git "status" "--porcelain=v2" "--branch"
                                  "--show-stash" "--untracked-files=all"))
               :hash hash
               :assume-unchanged (->> (git "-C" root "ls-files" "-v")
                                      str/split-lines
                                      (filter #(re-find #"^[a-z]" %))
                                      count))))))

(defn -main [& [for-prompt]]
  (when-let [state (state ".")]
    (println (str (str/join (map (if (= "for_prompt" for-prompt)
                                   render-prompt
                                   render-ansi)
                                 (segments state)))
                  " "))))

(when (= *file* (System/getProperty "babashka.file"))
  (apply -main *command-line-args*))
