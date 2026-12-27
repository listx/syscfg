#!/usr/bin/env bb
(ns name-windows
  (:require [babashka.fs :as fs]
            [babashka.process :refer [shell]]
            [cheshire.core :as json]
            [clojure.string :as str]))
(def window-fields
  [[:window-id "#{window_id}"]
   [:pane-id "#{pane_id}"]
   [:command "#{pane_current_command}"]
   [:path "#{pane_current_path}"]
   [:manual-name "#{?automatic-rename,,#{window_name}}"]
   [:host "#{host_short}"]
   ["@name" "#{@name}"]
   ["@color" "#{@color}"]
   ["@long_path" "#{@long_path}"]
   ["@short_path" "#{@short_path}"]
   [:title "#{pane_title}"]])

(defn parse-window
  [line]
  (zipmap (map first window-fields)
          (str/split line #"\t" (count window-fields))))

(defn get-window-type
  [manual-name
   pane-current-command
   claude-session?]
  (cond
    (or (str/starts-with? manual-name "ssh")
        (= pane-current-command "ssh")) :ssh
    (= pane-current-command "zsh") :zsh
    (= pane-current-command "emacsclient") :emacs
    (or (= pane-current-command "claude")
        (and claude-session?
             (re-matches #"\d+\.\d+\.\d+" pane-current-command))) :claude
    (= pane-current-command "tig") :tig
    (= pane-current-command "ddx") :ddx
    :else :other-command))

(def window-colors
  {:ssh "blue"
   :zsh "yellow"
   :emacs "white"
   :claude "red"
   :tig "blue"
   :ddx "green"
   :other-command "green"})

(defn- read-claude-sessions
  []
  (let [dir (fs/expand-home "~/.claude/sessions")]
    (when (fs/directory? dir)
      (keep #(try (json/parse-string (slurp (str %)))
                  (catch Exception _ nil))
            (fs/glob dir "*.json")))))

(defn claude-session-name
  "Return the name of the session in SESSIONS that runs in tmux pane PANE-ID."
  [sessions pane-id]
  (some (fn [{:strs [tmux name]}]
          (when (and tmux (str/ends-with? tmux (str "." pane-id)))
            name))
        sessions))

(defn find-repo-root
  "Return the root of the Git repo that DIR is in, or nil."
  [dir]
  (some #(when (fs/exists? (fs/path % ".git"))
           (str %))
        (take-while some? (iterate fs/parent (fs/path dir)))))

(defn get-modified-window-name
  "Name WINDOW of type WINDOW-TYPE, whose path is shown as SHORT-PATH."
  [{:keys [manual-name command pane-id host title]}
   window-type
   short-path
   claude-sessions]
  (case window-type
    :ssh (if (str/starts-with? manual-name "ssh") manual-name "ssh")
    :zsh short-path
    :emacs (format "e (%s)" (if (or (str/blank? title) (= host title))
                              short-path
                              title))
    :claude (format "c (%s)" (or (claude-session-name claude-sessions pane-id)
                                 short-path))
    :tig (format "t (%s)" short-path)
    :ddx (format "d (%s)" (fs/file-name short-path))
    command))

(defn- shorten-path
  [path]
  (-> (shell {:out :string}
             (str (fs/expand-home "~/syscfg/script/simplify_path.sh"))
             path)
      :out
      str/trimr))

(defn window-options
  "Return the options that WINDOW should have."
  [window shorten claude-sessions]
  (let [{:keys [manual-name command path pane-id]} window
        claude-session? (some? (claude-session-name claude-sessions pane-id))
        window-type (get-window-type manual-name command claude-session?)
        long-path (or (when (#{:tig :ddx} window-type) (find-repo-root path))
                      path)
        short-path (if (= long-path (window "@long_path"))
                     (window "@short_path")
                     (shorten long-path))]
    {"@name" (get-modified-window-name
              window window-type short-path claude-sessions)
     "@color" (window-colors window-type)
     "@long_path" long-path
     "@short_path" short-path}))

(defn set-option-args
  "Return the arguments for tmux that set those OPTIONS that WINDOW lacks."
  [window options]
  (mapcat (fn [[option value]]
            (when (not= value (window option))
              ["set" "-w" "-t" (:window-id window)
               option (str/replace value #";$" "\\\\;") ";"]))
          options))

(defn -main []
  (let [windows (->> (shell {:out :string}
                            "tmux" "list-windows" "-a" "-F"
                            (str/join "\t" (map second window-fields)))
                     :out
                     str/split-lines
                     distinct
                     (map parse-window))
        claude-sessions (read-claude-sessions)
        args (mapcat #(set-option-args
                       % (window-options % shorten-path claude-sessions))
                     windows)]
    (when (seq args)
      (apply shell {:continue true :out :string :err :string} "tmux" args))))
(when (= *file* (System/getProperty "babashka.file"))
  (-main))
