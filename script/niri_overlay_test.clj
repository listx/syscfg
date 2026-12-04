(ns niri-overlay-test
  (:require [clojure.test :refer [deftest is]]
            [niri-overlay :as sut]))

(defn- win [id ws col row & {:keys [focused]}]
  {:id id
   :workspace_id ws
   :is_focused (boolean focused)
   :layout {:pos_in_scrolling_layout (when col [col row])}})

(def workspaces
  [{:id 1 :output "DP-3" :is_focused true}
   {:id 2 :output "DP-3" :is_focused false}
   {:id 3 :output "DP-3" :is_focused false}
   {:id 4 :output "DP-2" :is_focused false}])

(deftest hidden-counts
  (is (= {:left 1 :right 2 :stacked 1 :workspaces 1 :empty? false}
         (sut/hidden-counts
          [(win 10 1 1 1)
           (win 11 1 2 1 :focused true)
           (win 12 1 2 2)
           (win 13 1 3 1)
           (win 14 1 4 1)
           (win 20 2 1 1)
           (win 40 4 1 1)]
          workspaces)))
  (is (= {:left 0 :right 0 :stacked 0 :workspaces 0 :empty? false}
         (sut/hidden-counts [(win 10 1 nil nil :focused true) (win 11 1 1 1)]
                            workspaces)))
  (is (= {:left 0 :right 0 :stacked 0 :workspaces 1 :empty? true}
         (sut/hidden-counts [(win 20 2 1 1)] workspaces))))

(deftest overlay-text
  (is (= "◀1  2▶  ↕1  ws+1"
         (sut/overlay-text {:left 1 :right 2 :stacked 1 :workspaces 1
                            :empty? false})))
  (is (= "2▶"
         (sut/overlay-text {:left 0 :right 2 :stacked 0 :workspaces 0
                            :empty? false})))
  (is (nil? (sut/overlay-text {:left 0 :right 0 :stacked 0 :workspaces 0
                               :empty? false})))
  (is (= "ws+0"
         (sut/overlay-text {:left 0 :right 0 :stacked 0 :workspaces 0
                            :empty? true}))))
