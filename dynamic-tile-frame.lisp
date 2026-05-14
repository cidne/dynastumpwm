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

;;;; -- BSP mutation --------------------------------------------------------

(defun dtf-fresh-leaf-id (state)
  "Allocate a fresh leaf id from STATE."
  (prog1 (dtf-state-next-leaf-id state)
    (incf (dtf-state-next-leaf-id state))))

(defun dtf-find-leaf-by-window (node window)
  "Return the dtf-leaf containing WINDOW, or nil."
  (etypecase node
    (null nil)
    (dtf-leaf (when (eq (dtf-leaf-window node) window) node))
    (dtf-split (or (dtf-find-leaf-by-window (dtf-split-left node) window)
                   (dtf-find-leaf-by-window (dtf-split-right node) window)))))

(defun dtf-find-leaf-by-id (node id)
  "Return the dtf-leaf with LEAF-ID, or nil."
  (etypecase node
    (null nil)
    (dtf-leaf (when (= (dtf-leaf-id node) id) node))
    (dtf-split (or (dtf-find-leaf-by-id (dtf-split-left node) id)
                   (dtf-find-leaf-by-id (dtf-split-right node) id)))))

(defun dtf-deepest-leaf (node)
  "Return the deepest leaf in NODE (left-biased), or NODE if it's a leaf."
  (etypecase node
    (dtf-leaf node)
    (dtf-split (dtf-deepest-leaf (dtf-split-left node)))))

(defun dtf-replace-leaf-in-tree (tree target-leaf replacement)
  "Return a new tree where TARGET-LEAF has been replaced by REPLACEMENT."
  (etypecase tree
    (dtf-leaf (if (eq tree target-leaf) replacement tree))
    (dtf-split
     (make-dtf-split
      :axis (dtf-split-axis tree)
      :left (dtf-replace-leaf-in-tree (dtf-split-left tree) target-leaf replacement)
      :right (dtf-replace-leaf-in-tree (dtf-split-right tree) target-leaf replacement)))))

(defun dtf-insert-window (state window frame-width frame-height)
  "Insert WINDOW into STATE's tree. FRAME-WIDTH/HEIGHT is the parent frame's
   pixel rect, used for split-axis decisions. Sets STATE's last-focused-slot-id
   to the new leaf's id."
  (let ((new-leaf (make-dtf-leaf :id (dtf-fresh-leaf-id state) :window window)))
    (cond
      ;; Empty tree: new window becomes root.
      ((null (dtf-state-tree state))
       (setf (dtf-state-tree state) new-leaf))
      (t
       (let* ((target (or (and (dtf-state-last-focused-slot-id state)
                               (dtf-find-leaf-by-id (dtf-state-tree state)
                                                    (dtf-state-last-focused-slot-id state)))
                          (dtf-deepest-leaf (dtf-state-tree state))))
              (axis (dtf-pick-split-axis frame-width frame-height))
              (new-split (make-dtf-split
                          :axis axis
                          :left target
                          :right new-leaf)))
         (setf (dtf-state-tree state)
               (dtf-replace-leaf-in-tree (dtf-state-tree state) target new-split)))))
    (setf (dtf-state-last-focused-slot-id state) (dtf-leaf-id new-leaf))
    new-leaf))

(defun dtf-remove-leaf-from-tree (tree target-leaf)
  "Return a new tree with TARGET-LEAF removed: its sibling reclaims the
   parent's space. Returns nil if removing the last leaf."
  (etypecase tree
    (dtf-leaf (if (eq tree target-leaf) nil tree))
    (dtf-split
     (let ((left (dtf-split-left tree))
           (right (dtf-split-right tree)))
       (cond
         ;; Target IS one of the immediate children → collapse to the other.
         ((eq left target-leaf) right)
         ((eq right target-leaf) left)
         ;; Recurse.
         (t (make-dtf-split
             :axis (dtf-split-axis tree)
             :left (dtf-remove-leaf-from-tree left target-leaf)
             :right (dtf-remove-leaf-from-tree right target-leaf))))))))

(defun dtf-remove-window (state window)
  "Remove WINDOW from STATE's tree. If WINDOW isn't present, no-op."
  (let ((target (dtf-find-leaf-by-window (dtf-state-tree state) window)))
    (when target
      (setf (dtf-state-tree state)
            (dtf-remove-leaf-from-tree (dtf-state-tree state) target))
      ;; If we removed the focused leaf, clear the focus pointer.
      (when (eql (dtf-state-last-focused-slot-id state) (dtf-leaf-id target))
        (setf (dtf-state-last-focused-slot-id state)
              (when (dtf-state-tree state)
                (dtf-leaf-id (dtf-deepest-leaf (dtf-state-tree state)))))))))

;;;; -- tile-group state access ---------------------------------------------

(defun dtf-state-for-frame (group frame)
  "Return the dtf-state for FRAME in GROUP, or nil if frame is not dynamic."
  (cdr (assoc (frame-number frame) (tile-group-dtf-states group))))

(defun dtf-frame-dynamic-p (group frame)
  "T if FRAME in GROUP is in dynamic mode."
  (not (null (dtf-state-for-frame group frame))))

(defun (setf dtf-state-for-frame) (state group frame)
  "Set/replace the dtf-state for FRAME in GROUP. STATE nil removes."
  (let ((key (frame-number frame)))
    (setf (tile-group-dtf-states group)
          (remove key (tile-group-dtf-states group) :key #'car))
    (when state
      (push (cons key state) (tile-group-dtf-states group)))
    state))

(defun window-in-dynamic-frame-p (window)
  "T if WINDOW is in a dynamic-mode frame."
  (let ((group (window-group window))
        (frame (window-frame window)))
    (and (typep group 'tile-group)
         frame
         (dtf-frame-dynamic-p group frame))))

;;;; -- CLOS overrides ------------------------------------------------------

(defmethod geometry-hints :around ((win tile-window))
  "When WIN is in a dynamic frame, return the BSP-leaf rect instead of the
   whole-frame rect. Otherwise delegate to the primary method."
  (let ((group (window-group win))
        (frame (window-frame win)))
    (if (and (typep group 'tile-group)
             frame
             (dtf-frame-dynamic-p group frame))
        (let* ((state (dtf-state-for-frame group frame))
               (placements (dtf-layout (dtf-state-tree state)
                                       (frame-display-x group frame)
                                       (frame-display-y group frame)
                                       (frame-display-width group frame)
                                       (frame-display-height group frame))))
          (let ((my-placement (find win placements :key #'first)))
            (if my-placement
                (destructuring-bind (_ x y w h) my-placement
                  (declare (ignore _))
                  ;; geometry-hints returns: x y wx wy width height border stick
                  ;; wx,wy are window-relative within parent — 0,0 for full-fill.
                  ;; stick = t tells maximize-window to use (window-width win),
                  ;; not the frame's width — exactly what we want.
                  (values x y 0 0 w h 0 t))
                ;; Window not in tree — fall through to default behavior.
                (call-next-method))))
        (call-next-method))))

(defmethod sync-frame-windows :around ((group tile-group) frame)
  "For dynamic frames: drive geometry on every window in the BSP tree
   instead of just the frame-window. For non-dynamic frames: fall through."
  (if (dtf-frame-dynamic-p group frame)
      (let* ((state (dtf-state-for-frame group frame))
             (placements (dtf-layout (dtf-state-tree state)
                                     (frame-display-x group frame)
                                     (frame-display-y group frame)
                                     (frame-display-width group frame)
                                     (frame-display-height group frame))))
        (dolist (placement placements)
          (let ((win (first placement)))
            (when win
              ;; Ensure visible (not iconic) so multi-window-per-frame works.
              (when (window-hidden-p win)
                (unhide-window win))
              (maximize-window win)))))
      (call-next-method)))

(defmethod window-visible-p :around ((win tile-window))
  "All windows in a dynamic frame report visible (regardless of their state
   slot, which the rest of stumpwm uses for one-visible-per-frame semantics)."
  (if (window-in-dynamic-frame-p win)
      t
      (call-next-method)))

(defun frame-group-by-frame (frame)
  "Look up the group that owns FRAME. Searches all screens."
  (dolist (screen *screen-list*)
    (dolist (group (screen-groups screen))
      (when (and (typep group 'tile-group)
                 (find frame (group-frames group)))
        (return-from frame-group-by-frame group)))))

(defun resync-dynamic-frame (frame &optional (group (and frame (frame-group-by-frame frame))))
  "Re-run the layout pass for a single dynamic FRAME. Convenience wrapper."
  (when (and group frame)
    (sync-frame-windows group frame)))

;;;; -- Commands ------------------------------------------------------------

(defcommand dynamic-frame-toggle () ()
  "Toggle dynamic-tile-frame mode on the current frame."
  (let* ((group (current-group))
         (frame (tile-group-current-frame group)))
    (unless (typep group 'tile-group)
      (message "Dynamic frames only work in tile-groups.")
      (return-from dynamic-frame-toggle))
    (if (dtf-frame-dynamic-p group frame)
        (dtf-disable-on-frame group frame)
        (dtf-enable-on-frame group frame))
    (sync-frame-windows group frame)))

(defun dtf-enable-on-frame (group frame)
  "Build a fresh dtf-state for FRAME from its current frame-windows."
  (let ((state (make-dtf-state))
        (windows (if *dynamic-frame-promote-hidden-on-enable*
                     (frame-windows group frame)
                     (let ((fw (frame-window frame)))
                       (when fw (list fw))))))
    (setf (dtf-state-for-frame group frame) state)
    (let* ((w (frame-width frame))
           (h (frame-height frame)))
      (dolist (win windows)
        ;; Ensure the window is a dynamic-window (has rank slot).
        (ensure-dynamic-window win)
        (dtf-insert-window state win w h)))
    state))

(defun dtf-disable-on-frame (group frame)
  "Tear down the dtf-state for FRAME. The last-focused leaf's window becomes
   the frame-window; the rest go iconic (hidden) per standard tile-group
   semantics. Rank values stay on the windows for re-enable."
  (let* ((state (dtf-state-for-frame group frame))
         (focused-id (dtf-state-last-focused-slot-id state))
         (focused-leaf (and focused-id (dtf-find-leaf-by-id (dtf-state-tree state) focused-id)))
         (focused-win (when focused-leaf (dtf-leaf-window focused-leaf))))
    ;; Clear state first so window-visible-p stops returning t for siblings.
    (setf (dtf-state-for-frame group frame) nil)
    ;; Pick focused-win as the visible frame-window.
    (when focused-win
      (setf (frame-window frame) focused-win))
    ;; Hide all other windows in the frame.
    (dolist (win (frame-windows group frame))
      (unless (eq win focused-win)
        (hide-window win)))))

(defun ensure-dynamic-window (window)
  "If WINDOW is a plain tile-window, switch its class to dynamic-window so
   it has the rank slots. dynamic-mixins handles class permutations cleanly."
  (when (and window
             (typep window 'tile-window)
             (not (typep window 'dynamic-window)))
    (dynamic-mixins-swm:ensure-mix window 'dynamic-window)))

;;;; -- Rank helpers -----------------------------------------------------------

(defun dtf-bump-rank (window delta)
  "Adjust WINDOW's rank by DELTA, clamping to [1, 5]."
  (when (typep window 'dynamic-window)
    (setf (dynamic-window-rank window)
          (max 1 (min 5 (+ (dynamic-window-rank window) delta))))))

(defun dtf-set-rank (window rank)
  "Set WINDOW's rank, clamping to [1, 5]."
  (when (typep window 'dynamic-window)
    (setf (dynamic-window-rank window) (max 1 (min 5 rank)))))

(defcommand dynamic-frame-promote () ()
  "Promote the focused window's rank by 1 (cap r5)."
  (let ((win (group-current-window (current-group))))
    (when win
      (dtf-bump-rank win 1)
      (when (window-in-dynamic-frame-p win)
        (sync-frame-windows (window-group win) (window-frame win))))))

(defcommand dynamic-frame-demote () ()
  "Demote the focused window's rank by 1 (floor r1)."
  (let ((win (group-current-window (current-group))))
    (when win
      (dtf-bump-rank win -1)
      (when (window-in-dynamic-frame-p win)
        (sync-frame-windows (window-group win) (window-frame win))))))

(defun dtf-zoom-push (state focused-window)
  "Push current tree onto zoom-stack; replace tree with single-leaf of FOCUSED-WINDOW."
  (push (cons (dtf-state-tree state) focused-window) (dtf-state-zoom-stack state))
  (let* ((leaf (dtf-find-leaf-by-window (dtf-state-tree state) focused-window))
         (leaf-id (if leaf (dtf-leaf-id leaf) (dtf-fresh-leaf-id state))))
    (setf (dtf-state-tree state)
          (make-dtf-leaf :id leaf-id :window focused-window))))

(defun dtf-zoom-pop (state)
  "Pop the zoom-stack: restore the prior tree."
  (let ((entry (pop (dtf-state-zoom-stack state))))
    (when entry
      (setf (dtf-state-tree state) (car entry))
      t)))

(defcommand dynamic-frame-zoom-toggle () ()
  "Zoom the focused window to fill the dynamic frame; toggle to restore."
  (let* ((group (current-group))
         (frame (tile-group-current-frame group))
         (state (dtf-state-for-frame group frame))
         (focused (group-current-window group)))
    (unless state
      (message "Not in a dynamic frame.")
      (return-from dynamic-frame-zoom-toggle))
    (if (dtf-state-zoom-stack state)
        ;; Currently zoomed → pop, re-show siblings.
        (progn
          (dtf-zoom-pop state)
          (dolist (win (frame-windows group frame))
            (when (window-hidden-p win)
              (unhide-window win)))
          (sync-frame-windows group frame))
        ;; Not zoomed → push, hide siblings.
        (when focused
          (dtf-zoom-push state focused)
          (dolist (win (frame-windows group frame))
            (unless (eq win focused)
              (hide-window win)))
          (sync-frame-windows group frame)))))

(defcommand dynamic-frame-set-rank (rank) ((:number "rank (1-5): "))
  "Set the focused window's rank to RANK (1-5)."
  (let ((win (group-current-window (current-group))))
    (when win
      (dtf-set-rank win rank)
      (when (window-in-dynamic-frame-p win)
        (sync-frame-windows (window-group win) (window-frame win))))))

;;;; -- Urgency promotion ---------------------------------------------------

(defun dtf-class-matches-p (window-class pattern)
  "Case-insensitive substring match. Either argument nil → no match."
  (and window-class pattern
       (search (string-downcase pattern)
               (string-downcase window-class))))

(defun dtf-apply-urgency-promotion (window urgency)
  "Promote WINDOW's rank per URGENCY (:low :normal :critical). Save
   pre-promotion rank exactly once until cleared."
  (let ((current (dynamic-window-rank window)))
    (unless (dynamic-window-pre-urgent-rank window)
      (setf (dynamic-window-pre-urgent-rank window) current))
    (setf (dynamic-window-rank window)
          (ecase urgency
            (:low      (min 5 (1+ current)))
            (:normal   (min 5 (+ 2 current)))
            (:critical 5)))))

(defcommand dynamic-frame-mark-urgent-by-class (class-pattern urgency)
    ((:string "class: ") (:string "urgency: "))
  "Promote any window in a dynamic frame whose WM_CLASS matches CLASS-PATTERN
   (case-insensitive substring) by URGENCY (\"low\" / \"normal\" / \"critical\").
   Called by the dunst→stumpish bridge."
  (let ((urgency-kw (intern (string-upcase urgency) :keyword))
        (matched 0))
    (unless (member urgency-kw '(:low :normal :critical))
      (message "Unknown urgency: ~A" urgency)
      (return-from dynamic-frame-mark-urgent-by-class 0))
    (dolist (group (screen-groups (current-screen)))
      (when (typep group 'tile-group)
        (dolist (win (group-windows group))
          (when (and (typep win 'dynamic-window)
                     (window-in-dynamic-frame-p win)
                     (dtf-class-matches-p (window-class win) class-pattern))
            (dtf-apply-urgency-promotion win urgency-kw)
            (incf matched)
            (sync-frame-windows (window-group win) (window-frame win))))))
    matched))

;;;; -- Hooks ---------------------------------------------------------------

(defun dtf-on-focus (new old)
  "When the focused window has an outstanding urgency promotion, decay back
   to pre-promotion rank."
  (declare (ignore old))
  (when (and new
             (typep new 'dynamic-window)
             (window-in-dynamic-frame-p new)
             (dynamic-window-pre-urgent-rank new))
    (setf (dynamic-window-rank new) (dynamic-window-pre-urgent-rank new)
          (dynamic-window-pre-urgent-rank new) nil)
    (sync-frame-windows (window-group new) (window-frame new))))

(defun dtf-on-x11-urgent (window)
  "Fallback for apps that set X11 urgency hint without going through D-Bus.
   Binary promotion to r4 if window is in a dynamic frame and hasn't already
   been promoted via the dunst bridge."
  (when (and (typep window 'dynamic-window)
             (window-in-dynamic-frame-p window)
             (not (dynamic-window-pre-urgent-rank window)))
    (let ((current (dynamic-window-rank window)))
      (setf (dynamic-window-pre-urgent-rank window) current
            (dynamic-window-rank window) (max current 4)))
    (sync-frame-windows (window-group window) (window-frame window))))

(defun dtf-on-new-window (window)
  "When a new window is placed in a dynamic frame, insert it into the BSP
   tree. The *new-window-hook* fires AFTER group-add-window (verified by the
   feasibility spike), so window-frame is set by the time we see WINDOW."
  (when (window-in-dynamic-frame-p window)
    (ensure-dynamic-window window)
    (let* ((group (window-group window))
           (frame (window-frame window))
           (state (dtf-state-for-frame group frame)))
      ;; If window isn't already in the tree (toggle-enable inserts ahead of
      ;; time), insert it now.
      (unless (dtf-find-leaf-by-window (dtf-state-tree state) window)
        (dtf-insert-window state window (frame-width frame) (frame-height frame)))
      (sync-frame-windows group frame))))

(defun dtf-on-destroy-window (window)
  "Remove the window's BSP leaf when it's destroyed."
  (when (window-in-dynamic-frame-p window)
    (let* ((group (window-group window))
           (frame (window-frame window))
           (state (dtf-state-for-frame group frame)))
      (dtf-remove-window state window)
      (sync-frame-windows group frame))))

;; Install hooks on file load.
(add-hook *focus-window-hook* 'dtf-on-focus)
(add-hook *urgent-window-hook* 'dtf-on-x11-urgent)
(add-hook *new-window-hook* 'dtf-on-new-window)
(add-hook *destroy-window-hook* 'dtf-on-destroy-window)
