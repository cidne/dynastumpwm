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

(fiasco:deftest test-layout-single-leaf ()
  ;; Single leaf fills the whole rect.
  (let* ((win (make-mock-ranked-window :rank 3))
         (tree (stumpwm::make-dtf-leaf :id 0 :window win))
         (result (stumpwm::dtf-layout tree 0 0 200 100
                                      :rank-accessor #'mock-ranked-window-rank)))
    (is (= 1 (length result)))
    (destructuring-bind (w x y dx dy) (first result)
      (is (eq w win)) (is (= x 0)) (is (= y 0)) (is (= dx 200)) (is (= dy 100)))))

(fiasco:deftest test-layout-2-leaves-vertical-split ()
  ;; Two leaves split vertically (side by side), equal weights → 50/50.
  (let* ((w1 (make-mock-ranked-window :rank 3))
         (w2 (make-mock-ranked-window :rank 3))
         (tree (stumpwm::make-dtf-split
                :axis :vertical
                :left (stumpwm::make-dtf-leaf :id 0 :window w1)
                :right (stumpwm::make-dtf-leaf :id 1 :window w2)))
         (result (stumpwm::dtf-layout tree 0 0 200 100
                                      :rank-accessor #'mock-ranked-window-rank)))
    (is (= 2 (length result)))
    (destructuring-bind (_ x1 _y dx _h) (first result)
      (declare (ignorable _ _y _h))
      (is (= 0 x1)) (is (= 100 dx)))
    (destructuring-bind (_ x2 _y dx _h) (second result)
      (declare (ignorable _ _y _h))
      (is (= 100 x2)) (is (= 100 dx)))))

(fiasco:deftest test-layout-2-leaves-weighted ()
  ;; Two leaves split vertically with weights 16:4 → 80% / 20% of width.
  ;; Width 200 → left gets 160, right gets 40.
  (let* ((w1 (make-mock-ranked-window :rank 5)) ; w=16
         (w2 (make-mock-ranked-window :rank 3)) ; w=4
         (tree (stumpwm::make-dtf-split
                :axis :vertical
                :left (stumpwm::make-dtf-leaf :id 0 :window w1)
                :right (stumpwm::make-dtf-leaf :id 1 :window w2)))
         (result (stumpwm::dtf-layout tree 0 0 200 100
                                      :rank-accessor #'mock-ranked-window-rank)))
    (destructuring-bind (_ _x _y dx _h) (first result)
      (declare (ignorable _ _x _y _h))
      (is (= 160 dx)))
    (destructuring-bind (_ x _y dx _h) (second result)
      (declare (ignorable _ _y _h))
      (is (= 160 x)) (is (= 40 dx)))))

(fiasco:deftest test-insert-into-empty-state ()
  (let ((state (stumpwm::make-dtf-state))
        (win (make-mock-ranked-window :rank 3)))
    (stumpwm::dtf-insert-window state win 200 100)
    (is (stumpwm::dtf-leaf-p (stumpwm::dtf-state-tree state)))
    (is (eq win (stumpwm::dtf-leaf-window (stumpwm::dtf-state-tree state))))))

(fiasco:deftest test-insert-second-window-splits-root ()
  (let* ((state (stumpwm::make-dtf-state))
         (w1 (make-mock-ranked-window :rank 3))
         (w2 (make-mock-ranked-window :rank 3)))
    (stumpwm::dtf-insert-window state w1 200 100)
    (stumpwm::dtf-insert-window state w2 200 100)
    (let ((root (stumpwm::dtf-state-tree state)))
      (is (stumpwm::dtf-split-p root))
      ;; Wide rect (200x100) → vertical split.
      (is (eq :vertical (stumpwm::dtf-split-axis root)))
      (is (eq w1 (stumpwm::dtf-leaf-window (stumpwm::dtf-split-left root))))
      (is (eq w2 (stumpwm::dtf-leaf-window (stumpwm::dtf-split-right root)))))))

(fiasco:deftest test-remove-leaf-from-2-leaf-tree-collapses ()
  (let* ((state (stumpwm::make-dtf-state))
         (w1 (make-mock-ranked-window :rank 3))
         (w2 (make-mock-ranked-window :rank 3)))
    (stumpwm::dtf-insert-window state w1 200 100)
    (stumpwm::dtf-insert-window state w2 200 100)
    (stumpwm::dtf-remove-window state w1)
    (let ((root (stumpwm::dtf-state-tree state)))
      (is (stumpwm::dtf-leaf-p root))
      (is (eq w2 (stumpwm::dtf-leaf-window root))))))

(fiasco:deftest test-remove-last-leaf-empties-tree ()
  (let ((state (stumpwm::make-dtf-state))
        (w1 (make-mock-ranked-window :rank 3)))
    (stumpwm::dtf-insert-window state w1 200 100)
    (stumpwm::dtf-remove-window state w1)
    (is (null (stumpwm::dtf-state-tree state)))))

(fiasco:deftest test-dynamic-window-rank-defaults ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (is (= 3 (stumpwm::dynamic-window-rank w)))
    (is (null (stumpwm::dynamic-window-pre-urgent-rank w)))
    (setf (stumpwm::dynamic-window-rank w) 5)
    (is (= 5 (stumpwm::dynamic-window-rank w)))))

(fiasco:deftest test-rank-clamp-high ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (setf (stumpwm::dynamic-window-rank w) 5)
    (stumpwm::dtf-bump-rank w 1)
    (is (= 5 (stumpwm::dynamic-window-rank w)))))

(fiasco:deftest test-rank-clamp-low ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (setf (stumpwm::dynamic-window-rank w) 1)
    (stumpwm::dtf-bump-rank w -1)
    (is (= 1 (stumpwm::dynamic-window-rank w)))))

(fiasco:deftest test-rank-set-clamps ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (stumpwm::dtf-set-rank w 7)
    (is (= 5 (stumpwm::dynamic-window-rank w)))
    (stumpwm::dtf-set-rank w -1)
    (is (= 1 (stumpwm::dynamic-window-rank w)))
    (stumpwm::dtf-set-rank w 3)
    (is (= 3 (stumpwm::dynamic-window-rank w)))))

(fiasco:deftest test-zoom-push-and-pop ()
  (let* ((state (stumpwm::make-dtf-state))
         (w1 (make-mock-ranked-window :rank 3))
         (w2 (make-mock-ranked-window :rank 3)))
    (stumpwm::dtf-insert-window state w1 200 100)
    (stumpwm::dtf-insert-window state w2 200 100)
    (let ((before (stumpwm::dtf-state-tree state)))
      (stumpwm::dtf-zoom-push state w1)
      (is (stumpwm::dtf-leaf-p (stumpwm::dtf-state-tree state)))
      (is (eq w1 (stumpwm::dtf-leaf-window (stumpwm::dtf-state-tree state))))
      (is (= 1 (length (stumpwm::dtf-state-zoom-stack state))))
      (stumpwm::dtf-zoom-pop state)
      (is (eq before (stumpwm::dtf-state-tree state))))))

(fiasco:deftest test-class-matches-p ()
  (is (stumpwm::dtf-class-matches-p "Firefox" "Firefox"))
  (is (stumpwm::dtf-class-matches-p "firefox" "Firefox"))
  (is (stumpwm::dtf-class-matches-p "FirefoxESR" "Firefox"))
  (is (stumpwm::dtf-class-matches-p "Firefox" "firefox"))
  (is (not (stumpwm::dtf-class-matches-p "Chrome" "Firefox")))
  (is (not (stumpwm::dtf-class-matches-p nil "Firefox")))
  (is (not (stumpwm::dtf-class-matches-p "Firefox" nil))))

(fiasco:deftest test-apply-urgency-promotion-saves-pre-urgent ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (setf (stumpwm::dynamic-window-rank w) 2)
    (stumpwm::dtf-apply-urgency-promotion w :critical)
    (is (= 5 (stumpwm::dynamic-window-rank w)))
    (is (= 2 (stumpwm::dynamic-window-pre-urgent-rank w)))))

(fiasco:deftest test-apply-urgency-promotion-low ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (setf (stumpwm::dynamic-window-rank w) 2)
    (stumpwm::dtf-apply-urgency-promotion w :low)
    (is (= 3 (stumpwm::dynamic-window-rank w)))))

(fiasco:deftest test-apply-urgency-promotion-normal ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (setf (stumpwm::dynamic-window-rank w) 1)
    (stumpwm::dtf-apply-urgency-promotion w :normal)
    (is (= 3 (stumpwm::dynamic-window-rank w)))))

(fiasco:deftest test-apply-urgency-promotion-does-not-double-save ()
  (let ((w (make-instance 'stumpwm::dynamic-window)))
    (setf (stumpwm::dynamic-window-rank w) 2
          (stumpwm::dynamic-window-pre-urgent-rank w) 2)
    (stumpwm::dtf-apply-urgency-promotion w :normal)
    (stumpwm::dtf-apply-urgency-promotion w :critical)
    (is (= 5 (stumpwm::dynamic-window-rank w)))
    (is (= 2 (stumpwm::dynamic-window-pre-urgent-rank w)))))
