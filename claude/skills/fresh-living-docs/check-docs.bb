#!/usr/bin/env bb
(require '[babashka.process :refer [shell]]
         '[clojure.string :as str])

(defn run [& args]
  (let [r (apply shell {:out :string :err :string :continue true} args)]
    (when (zero? (:exit r)) (:out r))))

(defn numbered [lines]
  (map-indexed (fn [i line] [(inc i) line]) lines))

(defn fresh-as-of [lines]
  (some (fn [[n line]]
          (when-let [[_ sha date] (re-find #"Fresh-as-of: ([0-9a-f]{40}) \((\d{4}-\d{2}-\d{2})\)" line)]
            {:line n :sha sha :date date}))
        (numbered lines)))

(def url-link
  #"https?://[^\s)\]>]+?/([0-9a-f]{40})/([^\s#)\]>]+)(?:#L(\d+)(?:-L?(\d+))?)?")

(def plain-link
  #"([\w./-]+):(\d+)(?:-(\d+))?@([0-9a-f]{7,40})")

(defn links [lines]
  (for [[n line] (numbered lines)
        [sha path start end] (concat
                              (map rest (re-seq url-link line))
                              (for [[_ path start end sha] (re-seq plain-link line)]
                                [sha path start end]))]
    {:line n
     :sha sha
     :path path
     :start (some-> start parse-long)
     :end (some-> (or end start) parse-long)}))

(def line-count
  (memoize
   (fn [sha path]
     (some-> (run "git" "show" (str sha ":" path))
             str/split-lines
             count))))

(defn check-link [doc-sha {:keys [sha path start end]}]
  (let [full (some-> (run "git" "rev-parse" "--verify" "--quiet" (str sha "^{commit}"))
                     str/trim)
        short (some-> full (subs 0 8))]
    (cond
      (nil? full)
      (str "names commit " sha ", which doesn't exist")

      (and doc-sha (not= full doc-sha))
      (str "is pinned to " short ", not to the doc's Fresh-as-of commit")

      (nil? (line-count full path))
      (str "names a file that doesn't exist at " short)

      (and start (or (< end start) (< start 1) (> end (line-count full path))))
      (str "names lines " start "-" end ", but the file has "
           (line-count full path) " lines at " short))))

(defn check-fresh-as-of [fresh]
  (if-not fresh
    [[1 "has no Fresh-as-of line"]]
    (let [{:keys [line sha date]} fresh]
      (if-not (run "git" "cat-file" "-e" (str sha "^{commit}"))
        [[line (str "Fresh-as-of names commit " sha ", which doesn't exist")]]
        (let [actual (str/trim (run "git" "show" "-s" "--format=%cs" sha))]
          (concat
           (when (str/blank? (run "git" "branch" "-r" "--contains" sha))
             [[line "Fresh-as-of names a commit that isn't on any remote branch"]])
           (when (not= actual date)
             [[line (str "Fresh-as-of gives the date " date
                         ", but the commit's date is " actual)]])))))))

(defn check-doc [doc]
  (let [lines (str/split-lines (slurp doc))
        fresh (fresh-as-of lines)
        problems (concat
                  (check-fresh-as-of fresh)
                  (for [link (links lines)
                        :let [problem (check-link (:sha fresh) link)]
                        :when problem]
                    [(:line link) (str "link to " (:path link) " " problem)]))]
    (doseq [[line problem] problems]
      (println (str doc ":" line ": " problem)))
    (count problems)))

(let [docs *command-line-args*]
  (when (empty? docs)
    (binding [*out* *err*]
      (println "usage: check-docs.bb DOC..."))
    (System/exit 2))
  (System/exit (if (pos? (reduce + (map check-doc docs))) 1 0)))
