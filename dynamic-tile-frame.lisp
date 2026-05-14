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
