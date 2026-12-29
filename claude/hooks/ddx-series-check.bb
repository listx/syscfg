#!/usr/bin/env bb
(require '[babashka.process :refer [shell]]
         '[cheshire.core :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(def input (json/parse-string (slurp *in*) true))
(def repo (or (:cwd input) "."))

(defn run [& args]
  (let [r (apply shell {:dir repo :out :string :err :string :continue true} args)]
    (when (zero? (:exit r)) (:out r))))

(defn done [] (System/exit 0))

(when (:stop_hook_active input) (done))
(when-not (run "git" "rev-parse" "--git-dir") (done))
(when (and (str/blank? (run "git" "for-each-ref" "--count=1" "refs/ddx"))
           (not (run "git" "config" "--local" "--get" "ddx.remote")))
  (done))
(when-not (run "git" "rev-parse" "--verify" "--quiet" "refs/heads/main") (done))

(def ddx (some-> (run "sh" "-c" "command -v ddx") str/trim not-empty))
(when-not ddx (done))

(def since
  (or (some->> (:transcript_path input)
               io/file
               (#(when (.exists %) %))
               io/reader
               line-seq
               (take 50)
               (keep #(re-find #"\"timestamp\":\"([^\"]+)\"" %))
               first
               second
               java.time.Instant/parse
               .getEpochSecond)
      (- (quot (System/currentTimeMillis) 1000) 86400)))

(def candidates
  (if (.exists (io/file repo ".jj"))
    (some-> (run "jj" "log" "--no-graph" "--ignore-working-copy"
                 "-r" "::visible_heads() ~ ::main ~ empty() ~ merges()"
                 "-T" "commit_id ++ \"\\n\"")
            str/split-lines)
    (some-> (run "git" "rev-list" "--no-merges" "main..HEAD") str/split-lines)))

(def mine
  (for [id (remove str/blank? candidates)
        :let [out (run "git" "log" "-1" "--format=%ct%n%s%n%B" id)
              [time subject & body] (some-> out str/split-lines)]
        :when (and time
                   (>= (parse-long time) since)
                   (some #(re-find #"(?i)^co-authored-by: claude" %) body))]
    {:id id :subject subject}))
(when (empty? mine) (done))

(def covered
  (set (for [series (some->> (run ddx "list" "--all") str/split-lines
                             (map #(first (str/split % #"\s+"))))
             :let [shown (run ddx "show" series)]
             :when shown
             line (str/split-lines shown)
             :let [[_ short] (re-find #"^\s+\d+ (?:[k-z]+ )?([0-9a-f]{7,})(?:\s|$)" line)]
             :when short]
         short)))

(def series-merges
  (some-> (if (.exists (io/file repo ".jj"))
            (run "jj" "log" "--no-graph" "--ignore-working-copy"
                 "-r" (str "(::visible_heads() ~ ::main) & merges()"
                           " & description(regex:'(?m)^Ddx-series: ')")
                 "-T" "parents.map(|p| p.commit_id()).join(\" \") ++ \"\\n\"")
            (run "git" "log" "--merges" "--grep=^Ddx-series: " "--format=%P"
                 "main..HEAD"))
          str/split-lines))

(def merged
  (set (for [parents (remove str/blank? series-merges)
             :let [[target tip] (str/split parents #" ")]
             id (some-> (run "git" "rev-list" tip (str "^" target))
                        str/split-lines)]
         id)))

(def missing
  (remove #(or (covered (subs (:id %) 0 7)) (merged (:id %))) mine))
(when (empty? missing) (done))

(println
 (json/generate-string
  {:decision "block"
   :reason (str "These commits you made this session aren't in any ddx series yet:\n"
                (str/join "\n" (map #(str "  " (subs (:id %) 0 8) " " (:subject %)) missing))
                "\nFollow the ddx-series skill: publish them as a series, or as the next "
                "version of the series they belong to, before you finish.")}))
