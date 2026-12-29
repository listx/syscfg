(ns name-windows-test
  (:require [babashka.fs :as fs]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [name-windows :as sut]))
(deftest get-window-type
  (is (= :other-command (sut/get-window-type "" "" false)))
  (is (= :other-command (sut/get-window-type "" "some-command" false)))
  (is (= :zsh (sut/get-window-type "" "zsh" false)))
  (is (= :ssh (sut/get-window-type "ssh" "some-command" false)))
  (is (= :ssh (sut/get-window-type "" "ssh" false)))
  (is (= :emacs (sut/get-window-type "emacsclient" "emacsclient" false)))
  (is (= :claude (sut/get-window-type "claude" "claude" false)))
  (is (= :tig (sut/get-window-type "tig" "tig" false)))
  (is (= :ddx (sut/get-window-type "" "ddx" false)))
  (testing "a version number is only Claude Code if the pane has a session"
    (is (= :claude (sut/get-window-type "" "2.1.358" true)))
    (is (= :other-command (sut/get-window-type "" "2.1.358" false))))
  (testing "a session doesn't hide what else runs in its pane"
    (is (= :zsh (sut/get-window-type "" "zsh" true)))))

(deftest get-modified-window-name
  (let [window {:manual-name "" :command "some-command" :pane-id "%2"
                :host "k0" :title "k0"}
        sessions [{"name" "ddx-e8" "tmux" "k0-0:@0.%2"}]
        get-name (fn [overrides window-type sessions]
                   (sut/get-modified-window-name
                    (merge window overrides) window-type "~/s" sessions))]
    (is (= "ssh" (get-name {} :ssh [])))
    (is (= "ssh->remote" (get-name {:manual-name "ssh->remote"} :ssh [])))
    (is (= "~/s" (get-name {} :zsh [])))
    (is (= "e (syscfg:emacs.org)"
           (get-name {:title "syscfg:emacs.org"} :emacs [])))
    (is (= "e (~/s)" (get-name {} :emacs [])))
    (is (= "e (~/s)" (get-name {:title ""} :emacs [])))
    (is (= "c (ddx-e8)" (get-name {} :claude sessions)))
    (is (= "c (~/s)" (get-name {} :claude [])))
    (is (= "t (~/s)" (get-name {} :tig [])))
    (is (= "d (s)" (get-name {} :ddx [])))
    (is (= "some-command" (get-name {} :other-command [])))))

(deftest claude-session-name
  (let [sessions [{"name" "ddx-e8" "tmux" "k0-0:@0.%2"}
                  {"name" "lilac-aa" "tmux" "k0-0:@13.%18"}
                  {"name" "no-tmux"}]]
    (is (= "ddx-e8" (sut/claude-session-name sessions "%2")))
    (is (= "lilac-aa" (sut/claude-session-name sessions "%18")))
    (is (nil? (sut/claude-session-name sessions "%1")))))

(deftest find-repo-root
  (let [root (fs/create-temp-dir)
        sub (fs/create-dirs (fs/path root "a" "b"))]
    (try
      (is (nil? (sut/find-repo-root (str sub))))
      (fs/create-dir (fs/path root ".git"))
      (is (= (str root) (sut/find-repo-root (str sub))))
      (is (= (str root) (sut/find-repo-root (str root))))
      (finally
        (fs/delete-tree root)))))

(deftest window-options
  (let [window (sut/parse-window
                (str/join "\t" ["@1" "%2" "zsh" "/long" "" "k0"
                                "old" "green" "/old" "/o" "a\ttitle"]))
        options (sut/window-options window (constantly "/l") [])]
    (is (= "a\ttitle" (:title window)))
    (is (= {"@name" "/l" "@color" "yellow"
            "@long_path" "/long" "@short_path" "/l"}
           options))
    (testing "an unchanged path isn't shortened again"
      (is (= options (sut/window-options (merge window options)
                                         #(throw (ex-info "shortened" {:path %}))
                                         []))))
    (testing "ddx in a subdirectory shows the root of its repo"
      (let [root (fs/create-temp-dir)
            sub (fs/create-dirs (fs/path root "a"))]
        (try
          (fs/create-dir (fs/path root ".git"))
          (is (= (format "d (%s)" (fs/file-name root))
                 (get (sut/window-options
                       (merge window {:command "ddx" :path (str sub)})
                       identity [])
                      "@name")))
          (is (= "d (~s)"
                 (get (sut/window-options
                       (merge window {:command "ddx" :path (str sub)})
                       (constantly "~s") [])
                      "@name")))
          (finally
            (fs/delete-tree root)))))
    (testing "Claude Code that runs under its version number"
      (is (= {"@name" "c (ddx-e8)" "@color" "red"}
             (select-keys
              (sut/window-options (merge window {:command "2.1.358"})
                                  identity
                                  [{"name" "ddx-e8" "tmux" "k0-0:@1.%2"}])
              ["@name" "@color"]))))
    (testing "only changed options are set"
      (is (empty? (sut/set-option-args (merge window options) options)))
      (is (= ["set" "-w" "-t" "@1" "@name" "/l" ";"]
             (sut/set-option-args (merge window options {"@name" "old"})
                                  options))))
    (testing "a semicolon at the end is escaped"
      (is (= ["set" "-w" "-t" "@1" "@name" "a;b\\;" ";"]
             (sut/set-option-args window {"@name" "a;b;"}))))))
