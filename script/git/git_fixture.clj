(ns git-fixture
  (:require [babashka.fs :as fs]
            [babashka.process :refer [shell]]
            [clojure.string :as str]))
(def env
  {"GIT_CONFIG_GLOBAL" "/dev/null"
   "GIT_CONFIG_SYSTEM" "/dev/null"
   "GIT_AUTHOR_NAME" "Test"
   "GIT_AUTHOR_EMAIL" "test@example.com"
   "GIT_COMMITTER_NAME" "Test"
   "GIT_COMMITTER_EMAIL" "test@example.com"})

(defn git
  "Run Git in DIR and return what it prints."
  [dir & args]
  (-> (apply shell {:out :string :err :string :extra-env env}
             "git" "-C" (str dir) args)
      :out
      str/trim-newline))

(defn with-repo
  "Call F with the directory of a new, empty repository."
  [f]
  (fs/with-temp-dir [dir {}]
    (git dir "init" "--initial-branch=main")
    (f (str dir))))
