;;;; DYNAMIC TILE FRAME — per-frame BSP tiling for tile-groups.
;;;;
;;;; Unlike dynamic-group (which is head-level master+stack), this lets any
;;;; tile-group frame become "dynamic": all its windows are visible at
;;;; rank-weighted proportional sizes, positions are slot-stable, and
;;;; notifications can promote windows via urgency hints.

(in-package :stumpwm)

(export '(dynamic-frame-toggle
          dynamic-frame-promote
          dynamic-frame-demote
          dynamic-frame-set-rank
          dynamic-frame-zoom-toggle
          dynamic-frame-mark-urgent-by-class
          *rank-weights*
          *dynamic-frame-min-window-size*
          *dynamic-frame-promote-hidden-on-enable*))

;; Tunables (defparameters in §3).
;; Structs (defined in §4).
;; BSP ops (§5-7).
;; Layout (§8).
;; CLOS overrides (§9-11).
;; Commands (§12-15).
;; Hooks (§16-18).
;; Mode-line (§19).

;;;; -- Tunables ------------------------------------------------------------

(defparameter *rank-weights* #(1 2 4 8 16)
  "Weight per rank (1..5). Geometric doubling. Indexed by (1- rank).")

(defparameter *dynamic-frame-min-window-size* (cons 120 80)
  "Minimum (width . height) in pixels for any window in a dynamic frame.
   Inserts that would force a sibling below this threshold are refused.")

(defparameter *dynamic-frame-promote-hidden-on-enable* t
  "When enabling dynamic mode on a frame that has hidden windows, promote
   them all to visible. When nil, only the current frame-window is brought
   into the tree at enable.")

;;;; -- Structs -------------------------------------------------------------

(defstruct dtf-leaf
  "A leaf in the BSP tree — one window in one slot."
  (id 0 :type integer)
  window)

(defstruct dtf-split
  "An internal node in the BSP tree — a horizontal or vertical split."
  (axis :horizontal :type (member :horizontal :vertical))
  left
  right)

(defstruct dtf-state
  "Per-frame dynamic-mode state. Lives in tile-group-dtf-states alist."
  tree
  (zoom-stack nil :type list)
  (last-focused-slot-id nil)
  (next-leaf-id 0 :type integer))

;;;; -- Weight computation --------------------------------------------------

(defun dtf-rank-weight (rank)
  "Return the weight value for a rank integer 1..5."
  (declare (type integer rank))
  (aref *rank-weights* (1- rank)))

(defun dtf-subtree-weight (node &key (rank-accessor #'dynamic-window-rank))
  "Sum of weights for all leaves in NODE's subtree. RANK-ACCESSOR is the
   function used to read rank from a window; defaults to dynamic-window-rank
   for production; tests pass a mock accessor."
  (etypecase node
    (dtf-leaf (dtf-rank-weight (funcall rank-accessor (dtf-leaf-window node))))
    (dtf-split (+ (dtf-subtree-weight (dtf-split-left node) :rank-accessor rank-accessor)
                  (dtf-subtree-weight (dtf-split-right node) :rank-accessor rank-accessor)))))

;;;; -- Split-axis decision -------------------------------------------------

(defun dtf-pick-split-axis (width height)
  "Pick the split axis that produces the most-square children. A wide rect
   splits vertically (line is vertical); a tall rect splits horizontally
   (line is horizontal). Ties go to :horizontal for determinism."
  (if (> width height) :vertical :horizontal))

;;;; -- Layout pass ---------------------------------------------------------

(defun dtf-layout (node x y width height &key (rank-accessor #'dynamic-window-rank))
  "Compute (window x y width height) tuples for every leaf in NODE,
   given the parent rectangle (X Y WIDTH HEIGHT). Returns a list."
  (etypecase node
    (dtf-leaf
     (list (list (dtf-leaf-window node) x y width height)))
    (dtf-split
     (let* ((wl (dtf-subtree-weight (dtf-split-left node)  :rank-accessor rank-accessor))
            (wr (dtf-subtree-weight (dtf-split-right node) :rank-accessor rank-accessor))
            (total (+ wl wr)))
       (ecase (dtf-split-axis node)
         (:vertical
          ;; Vertical split line — children left/right.
          (let* ((left-width (floor (* width wl) total))
                 (right-width (- width left-width)))
            (append (dtf-layout (dtf-split-left node)
                                x y left-width height
                                :rank-accessor rank-accessor)
                    (dtf-layout (dtf-split-right node)
                                (+ x left-width) y right-width height
                                :rank-accessor rank-accessor))))
         (:horizontal
          ;; Horizontal split line — children top/bottom.
          (let* ((top-height (floor (* height wl) total))
                 (bottom-height (- height top-height)))
            (append (dtf-layout (dtf-split-left node)
                                x y width top-height
                                :rank-accessor rank-accessor)
                    (dtf-layout (dtf-split-right node)
                                x (+ y top-height) width bottom-height
                                :rank-accessor rank-accessor)))))))))
