(ns emacs-buffers-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [emacs-buffers :as sut]))
(deftest parse-buffers
  (is (= ["*scratch*" "a \"quoted\" name" "back\\slash"]
         (sut/parse-buffers
          "\"*scratch*\na \\\"quoted\\\" name\\nback\\\\slash\"\n"))))

(deftest kill-elisp
  (is (str/includes? (sut/kill-elisp "a \"b\" \\c")
                     "(switch-to-buffer \"a \\\"b\\\" \\\\c\")")))
