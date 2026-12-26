#!/usr/bin/env bb
(require '[babashka.process :refer [shell]]
         '[clojure.string :as str])

(defn run [& args]
  (let [r (apply shell {:out :string :err :string :continue true} args)]
    (when (zero? (:exit r)) (:out r))))

(defn numbered [lines]
  (map-indexed (fn [i line] [(inc i) line]) lines))

(defn freshness [lines]
  (some (fn [[n line]]
          (when-let [[_ sha date] (re-find #"Freshness: ([0-9a-f]{40}) \((\d{4}-\d{2}-\d{2})\)" line)]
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
      (str "is pinned to " short ", not to the doc's Freshness commit")

      (nil? (line-count full path))
      (str "names a file that doesn't exist at " short)

      (and start (or (< end start) (< start 1) (> end (line-count full path))))
      (str "names lines " start "-" end ", but the file has "
           (line-count full path) " lines at " short))))

(defn check-freshness [fresh]
  (if-not fresh
    [[1 "has no Freshness line"]]
    (let [{:keys [line sha date]} fresh]
      (if-not (run "git" "cat-file" "-e" (str sha "^{commit}"))
        [[line (str "Freshness names commit " sha ", which doesn't exist")]]
        (let [actual (str/trim (run "git" "show" "-s" "--format=%cs" sha))]
          (concat
           (when (str/blank? (run "git" "branch" "-r" "--contains" sha))
             [[line "Freshness names a commit that isn't on any remote branch"]])
           (when (not= actual date)
             [[line (str "Freshness gives the date " date
                         ", but the commit's date is " actual)]])))))))

(defn plural [n noun]
  (str n " " noun (when (not= 1 n) "s")))

(defn check-lag [target fresh]
  (let [{:keys [line sha]} fresh
        time #(parse-long (str/trim (run "git" "show" "-s" "--format=%ct" %)))]
    (cond
      (not (and target fresh (run "git" "cat-file" "-e" (str sha "^{commit}"))))
      {}

      (not (run "git" "merge-base" "--is-ancestor" sha target))
      {:problems [[line (str "Freshness names a commit that isn't in the history of "
                             target)]]}

      :else
      (let [commits (parse-long (str/trim (run "git" "rev-list" "--count"
                                               (str sha ".." target))))
            days (quot (- (time target) (time sha)) 86400)]
        (when (pos? commits)
          {:notes [[line (str "Freshness is " (plural commits "commit") " and "
                              (plural days "day") " behind " target)]]})))))

(defn touched [target fresh links]
  (let [{:keys [sha]} fresh
        paths (distinct (map :path links))
        span (str sha ".." target)]
    (when (and target fresh (seq paths)
               (run "git" "cat-file" "-e" (str sha "^{commit}"))
               (run "git" "merge-base" "--is-ancestor" sha target))
      (for [commit (some-> (apply run "git" "log" "--no-merges" "--reverse" "--format=%H"
                                  span "--" paths)
                           str/split-lines)
            :let [changed (some-> (apply run "git" "diff-tree" "--no-commit-id" "--name-only"
                                         "-r" commit "--" paths)
                                  str/split-lines)
                  reference (str/trim (run "git" "show" "--no-patch" "--format=reference"
                                           commit))]]
        [(:line fresh) (str reference " touches " (str/join ", " changed))]))))

(def block-link
  #"\[\[id:|<#+ (?!(?:https?|mailto|file|commit):[^:])")

(defn skipped-block-links [fresh lines]
  (let [n (count (mapcat #(re-seq block-link %) lines))]
    (when (pos? n)
      [[(:line fresh 1) (str "--touched skipped " (plural n "link")
                             " to blocks, so check the linked blocks by hand")]])))

(defn check-doc [{:keys [target touched?]} doc]
  (let [lines (str/split-lines (slurp doc))
        fresh (freshness lines)
        lag (check-lag target fresh)
        problems (concat
                  (check-freshness fresh)
                  (:problems lag)
                  (for [link (links lines)
                        :let [problem (check-link (:sha fresh) link)]
                        :when problem]
                    [(:line link) (str "link to " (:path link) " " problem)]))
        notes (concat
               (:notes lag)
               (when touched? (touched target fresh (links lines)))
               (when touched? (skipped-block-links fresh lines)))]
    (doseq [[line problem] problems]
      (println (str doc ":" line ": " problem)))
    (doseq [[line note] notes]
      (println (str doc ":" line ": note: " note)))
    (count problems)))

(let [usage (fn [msg]
              (binding [*out* *err*]
                (println msg))
              (System/exit 2))
      [opts docs] (loop [opts {} args *command-line-args*]
                    (case (first args)
                      "--target" (recur (assoc opts :target (second args)) (drop 2 args))
                      "--touched" (recur (assoc opts :touched? true) (rest args))
                      [opts args]))
      {:keys [target touched?]} opts]
  (when (empty? docs)
    (usage "usage: check-docs.bb [--target REV] [--touched] DOC..."))
  (when (and touched? (not target))
    (usage "check-docs.bb: --touched needs --target"))
  (when (and target (not (run "git" "rev-parse" "--verify" "--quiet" (str target "^{commit}"))))
    (usage (str "check-docs.bb: " target " isn't a commit")))
  (System/exit (if (pos? (reduce + (map #(check-doc opts %) docs))) 1 0)))
