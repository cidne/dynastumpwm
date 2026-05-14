(in-package #:stumpwm-tests)

;; Smoke test to verify the file loads + structs are accessible.
(fiasco:deftest test-dtf-structs-defined ()
  (let ((leaf (stumpwm::make-dtf-leaf :id 0 :window nil))
        (split (stumpwm::make-dtf-split :axis :horizontal :left nil :right nil))
        (state (stumpwm::make-dtf-state)))
    (is (stumpwm::dtf-leaf-p leaf))
    (is (stumpwm::dtf-split-p split))
    (is (stumpwm::dtf-state-p state))
    (is (= 0 (stumpwm::dtf-leaf-id leaf)))
    (is (eq :horizontal (stumpwm::dtf-split-axis split)))
    (is (null (stumpwm::dtf-state-tree state)))))

(fiasco:deftest test-rank-weight ()
  (is (= 1  (stumpwm::dtf-rank-weight 1)))
  (is (= 2  (stumpwm::dtf-rank-weight 2)))
  (is (= 4  (stumpwm::dtf-rank-weight 3)))
  (is (= 8  (stumpwm::dtf-rank-weight 4)))
  (is (= 16 (stumpwm::dtf-rank-weight 5))))

;; Helper that fakes a window-with-rank so we can test without real windows.
(defstruct mock-ranked-window rank)

(fiasco:deftest test-subtree-weight-leaf ()
  (let* ((win (make-mock-ranked-window :rank 3))
         (leaf (stumpwm::make-dtf-leaf :id 0 :window win)))
    (is (= 4 (stumpwm::dtf-subtree-weight leaf :rank-accessor #'mock-ranked-window-rank)))))

(fiasco:deftest test-subtree-weight-tree ()
  ;; Tree:    split
  ;;          /    \
  ;;      leaf(r5)  split
  ;;                /    \
  ;;            leaf(r2) leaf(r1)
  ;; Weights: 16 + 2 + 1 = 19
  (let* ((w1 (make-mock-ranked-window :rank 5))
         (w2 (make-mock-ranked-window :rank 2))
         (w3 (make-mock-ranked-window :rank 1))
         (tree (stumpwm::make-dtf-split
                :axis :vertical
                :left (stumpwm::make-dtf-leaf :id 1 :window w1)
                :right (stumpwm::make-dtf-split
                        :axis :horizontal
                        :left (stumpwm::make-dtf-leaf :id 2 :window w2)
                        :right (stumpwm::make-dtf-leaf :id 3 :window w3)))))
    (is (= 19 (stumpwm::dtf-subtree-weight tree :rank-accessor #'mock-ranked-window-rank)))))

(fiasco:deftest test-pick-split-axis-wide ()
  ;; Wide rect (200x100): split vertically (line is vertical) so children are side by side.
  (is (eq :vertical (stumpwm::dtf-pick-split-axis 200 100))))

(fiasco:deftest test-pick-split-axis-tall ()
  ;; Tall rect (100x200): split horizontally so children are stacked.
  (is (eq :horizontal (stumpwm::dtf-pick-split-axis 100 200))))

(fiasco:deftest test-pick-split-axis-square ()
  ;; Tied: deterministic — pick horizontal so identical rects produce identical trees.
  (is (eq :horizontal (stumpwm::dtf-pick-split-axis 100 100))))
