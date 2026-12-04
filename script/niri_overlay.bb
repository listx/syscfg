#!/usr/bin/env bb
(ns niri-overlay
  (:require [babashka.process :refer [process shell]]
            [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]))
(defn hidden-counts
  "Count what the focused workspace and its monitor hide from view."
  [windows workspaces]
  (let [ws (first (filter :is_focused workspaces))
        on-ws (filter #(= (:id ws) (:workspace_id %)) windows)
        positions (keep #(get-in % [:layout :pos_in_scrolling_layout]) on-ws)
        [col _] (some #(when (:is_focused %)
                         (get-in % [:layout :pos_in_scrolling_layout]))
                      on-ws)
        cols (set (map first positions))
        busy (set (map :workspace_id windows))]
    {:left (if col (count (filter #(< % col) cols)) 0)
     :right (if col (count (filter #(> % col) cols)) 0)
     :stacked (if col (dec (count (filter #(= col (first %)) positions))) 0)
     :workspaces (count (filter #(and (= (:output ws) (:output %))
                                      (not= (:id ws) (:id %))
                                      (busy (:id %)))
                                workspaces))
     :empty? (empty? on-ws)}))

(defn overlay-text
  "Describe the hidden windows, or return nil if nothing is hidden."
  [{:keys [left right stacked workspaces empty?]}]
  (let [parts (cond-> []
                (pos? left) (conj (str "◀" left))
                (pos? right) (conj (str right "▶"))
                (pos? stacked) (conj (str "↕" stacked))
                (or (pos? workspaces) empty?) (conj (str "ws+" workspaces)))]
    (when (seq parts)
      (str/join "  " parts))))

(defn niri-json
  "Ask niri for its list of WHAT, such as \"windows\"."
  [what]
  (-> (shell {:out :string} "niri" "msg" "--json" what)
      :out
      (json/parse-string true)))

(defn show-overlay
  "Show TEXT on OUTPUT in place of the popup with ID, and return the new popup's
  ID."
  [text output id]
  (-> (apply shell {:out :string}
             "notify-send" "--app-name=niri-overlay" "--expire-time=600"
             "--transient" "--print-id" (str "--category=" output)
             (concat (when id [(str "--replace-id=" id)]) [text]))
      :out
      str/trim))

(defn dismiss-overlay
  "Close the popup with ID, if it's still showing."
  [id]
  (shell {:continue true :out :string :err :string}
         "makoctl" "dismiss" "-n" id))

(def trigger-events #{:WindowFocusChanged :WorkspaceActivated})

(defn update-overlay
  "Show the popup for where the focus is now, and return the new IDS."
  [ids]
  (let [windows (niri-json "windows")
        workspaces (niri-json "workspaces")
        output (:output (first (filter :is_focused workspaces)))
        text (overlay-text (hidden-counts windows workspaces))]
    (doseq [[o id] ids :when (not= o output)]
      (dismiss-overlay id))
    (if text
      {output (show-overlay text output (ids output))}
      (select-keys ids [output]))))

(defn -main []
  (let [events (process ["niri" "msg" "--json" "event-stream"] {:err :inherit})
        reader (io/reader (:out events))]
    (loop [ids {}
           pending? false]
      (when-let [line (.readLine reader)]
        (let [pending? (or pending?
                           (boolean (trigger-events
                                     (key (first (json/parse-string line true))))))]
          (if (and pending? (not (.ready reader)))
            (recur (update-overlay ids) false)
            (recur ids pending?)))))))

(when (= *file* (System/getProperty "babashka.file"))
  (-main))
