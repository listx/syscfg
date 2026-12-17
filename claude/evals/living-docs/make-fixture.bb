#!/usr/bin/env bb
(require '[babashka.fs :as fs]
         '[babashka.process :refer [shell]]
         '[clojure.string :as str])

(when (or (not= 1 (count *command-line-args*))
          (fs/exists? (first *command-line-args*)))
  (binding [*out* *err*]
    (println "usage: make-fixture.bb DIR (DIR must not exist yet)"))
  (System/exit 2))

(def src (fs/path (fs/parent (fs/absolutize *file*)) "fixture"))
(def out (fs/absolutize (first *command-line-args*)))
(def kv (str (fs/path out "kv")))
(def remote (str (fs/path out "remote.git")))

(def day (atom 0))

(defn git [& args]
  (let [date (format "2026-01-%02dT12:00:00Z" @day)]
    (-> (apply shell {:dir kv
                      :out :string
                      :extra-env {"GIT_AUTHOR_NAME" "Fixture"
                                  "GIT_AUTHOR_EMAIL" "fixture@example.com"
                                  "GIT_AUTHOR_DATE" date
                                  "GIT_COMMITTER_NAME" "Fixture"
                                  "GIT_COMMITTER_EMAIL" "fixture@example.com"
                                  "GIT_COMMITTER_DATE" date}}
               "git" args)
        :out
        str/trim)))

(defn commit [msg]
  (swap! day inc)
  (git "add" "--all")
  (git "-c" "commit.gpgsign=false" "-c" "core.hooksPath=/dev/null"
       "commit" "--quiet" "-m" msg))

(shell "git" "init" "--quiet" "--bare" remote)
(shell "git" "init" "--quiet" "--initial-branch=main" kv)
(git "remote" "add" "origin" remote)

(defn put-file [from to]
  (let [dest (fs/path kv to)]
    (fs/create-dirs (fs/parent dest))
    (fs/copy (fs/path src from) dest {:replace-existing true :copy-attributes true})))

(defn edit [path f]
  (let [file (str (fs/path kv path))
        old (slurp file)
        new (f old)]
    (when (= old new)
      (throw (ex-info (str "edit changed nothing in " path) {})))
    (spit file new)))

(put-file "kv/store.sh" "kv/store.sh")
(put-file "kv/cli.sh" "kv/cli.sh")
(commit "kv: add a key-value store with a CLI")

(let [base (git "rev-parse" "HEAD")
      date (git "show" "-s" "--format=%cs" base)]
  (doseq [doc ["architecture.md" "invariants.md" "glossary.md"]]
    (put-file (str "docs/" doc) (str "docs/" doc))
    (edit (str "docs/" doc)
          #(-> %
               (str/replace "@BASE@" base)
               (str/replace "@DATE@" date)
               (str/replace "@SHORT@" (subs base 0 8))))))
(commit "docs: add living docs")

(put-file "store-per-key.sh" "kv/store.sh")
(commit "store: keep one file per key

The store rewrote all of data.txt on every put, which got slow as the
data grew. Keep each key in its own file under data/ instead, so that a
put writes only that key's file.")

(edit "kv/cli.sh" #(str/replace % "NAMSPACE" "NAMESPACE"))
(edit "kv/store.sh" #(str/replace % "\tcheck_key \"$2\"\n" ""))
(commit "cli: fix typo in usage message")

(edit "kv/store.sh" #(str/replace % "ns_key" "bucket_key"))
(commit "store: tidy up")

(git "push" "--quiet" "origin" "main")
(println (str "Built the fixture in " kv "."))
