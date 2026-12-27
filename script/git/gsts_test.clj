(ns gsts-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [git-fixture :refer [git with-repo]]
            [gsts :as sut]))
(deftest parse-status
  (is (= {:branch "main" :staged? true :unstaged? true :untracked 2 :stashed 3
          :ahead 1 :behind 0}
         (sut/parse-status
          (str/join "\n" ["# branch.oid 1234"
                          "# branch.head main"
                          "# branch.upstream origin/main"
                          "# branch.ab +1 -0"
                          "# stash 3"
                          "1 M. N... 100644 100644 100644 1 2 staged"
                          "1 .M N... 100644 100644 100644 1 2 unstaged"
                          "? a"
                          "? b"]))))
  (is (= {:branch "(detached)" :staged? false :unstaged? false :untracked 0
          :stashed 0 :ahead nil :behind nil}
         (sut/parse-status "# branch.oid 1234\n# branch.head (detached)\n"))))

(deftest segments
  (let [state {:hash "abc" :branch "main" :staged? false :unstaged? false
               :untracked 0 :stashed 0 :assume-unchanged 0}]
    (is (= ["abc:" "-" "-" "-" "-" ":main"] (sut/segments state)))
    (is (= ["abc:" "-" "-" "-" "-"]
           (sut/segments (assoc state :branch "(detached)"))))
    (is (= ["abc:" [208 "X"] ["yellow" "9"] [196 "!"] [201 "1"] ":main"
            ["green" "\u25b2"] ["red" "\u25bc"]]
           (sut/segments (assoc state :staged? true :unstaged? true :untracked 9
                                :stashed 10 :assume-unchanged 1
                                :ahead 1 :behind 2))))
    (is (= ["default" "\u25cf"]
           (last (sut/segments (assoc state :ahead 0 :behind 0)))))))

(deftest render
  (is (= ":50%" (sut/render-ansi ":50%")))
  (is (= ":50%%" (sut/render-prompt ":50%")))
  (is (= "\u001b[1;32mC\u001b[0m" (sut/render-ansi ["green" "C"])))
  (is (= "\u001b[1;38;5;208mX\u001b[0m" (sut/render-ansi [208 "X"])))
  (is (= "%B%F{208}X%b%f" (sut/render-prompt [208 "X"]))))

(deftest state
  (with-repo
    (fn [dir]
      (is (nil? (sut/state dir)))
      (doseq [file ["a" "b"]]
        (spit (str dir "/" file) "old"))
      (git dir "add" ".")
      (git dir "commit" "-m" "commit")
      (git dir "update-index" "--assume-unchanged" "b")
      (spit (str dir "/a") "new")
      (spit (str dir "/c") "new")
      (is (= {:hash (git dir "rev-parse" "--short" "HEAD")
              :branch "main" :staged? false :unstaged? true :untracked 1
              :stashed 0 :assume-unchanged 1 :ahead nil :behind nil}
             (sut/state dir))))))
