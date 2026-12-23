#!/usr/bin/env bb
(require '[babashka.process :refer [shell]]
         '[cheshire.core :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(def cwd (or (:cwd (json/parse-string (slurp *in*) true)) "."))

(defn run [dir & args]
  (let [r (apply shell {:dir dir :out :string :err :string :continue true} args)]
    (when (zero? (:exit r)) (:out r))))

(def root (some-> (run cwd "git" "rev-parse" "--show-toplevel") str/trim not-empty))

(def docs
  (when root
    (for [path (some-> (run root "git" "ls-files" "--"
                            ":(glob)**/invariants.md" ":(glob)**/invariants.org")
                       str/split-lines)
          :let [file (io/file root path)]
          :when (and (not (str/blank? path)) (.exists file))
          :let [text (slurp file)]
          :when (re-find #"(?m)^Freshness: [0-9a-f]{40}" text)]
      {:path path :text text})))

(defn headings [text]
  (filter #(re-find #"^(\*+|#+) " %) (str/split-lines text)))

(doseq [{:keys [path text]} docs]
  (println (str "This repo's invariants, which no change may break without the user's "
                "agreement, are in " path ". Read it before planning a change to how "
                "the code behaves. Its headings:\n"))
  (run! println (headings text)))
