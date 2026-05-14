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
