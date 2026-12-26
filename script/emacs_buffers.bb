#!/usr/bin/env bb
(ns emacs-buffers
  (:require [babashka.process :refer [shell]]
            [clojure.edn :as edn]
            [clojure.string :as str]))
(def list-elisp
  "(mapconcat #'identity
              (cl-sort (mapcar #'buffer-name (buffer-list))
                       #'string-lessp :key #'downcase)
              \"\\n\")")

(defn parse-buffers
  "Return the buffer names in OUTPUT, which is what emacsclient printed."
  [output]
  (str/split-lines (edn/read-string output)))

(defn kill-elisp [buffer]
  (format "(progn (switch-to-buffer %s)
                  (or (kill-current-buffer) (with-editor-cancel t)))"
          (pr-str buffer)))

(defn emacs-eval [opts socket elisp]
  (shell (merge {:continue true} opts)
         "emacsclient" "--socket-name" socket "--eval" elisp))

(defn usage []
  (binding [*out* *err*]
    (println "usage: emacs_list_buffers [SOCKET]")
    (println "       emacs_kill_buffer <SOCKET> <EMACS_BUFFER>"))
  1)

(defn -main [& [command socket buffer :as args]]
  (case [command (count args)]
    (["list" 1] ["list" 2])
    (let [{:keys [exit out]} (emacs-eval {:out :string} (or socket "default")
                                         list-elisp)]
      (when (zero? exit)
        (run! println (parse-buffers out)))
      exit)
    ["kill" 3] (:exit (emacs-eval {} socket (kill-elisp buffer)))
    (usage)))

(when (= *file* (System/getProperty "babashka.file"))
  (System/exit (apply -main *command-line-args*)))
