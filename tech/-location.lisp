;;; Filename: -location.lisp

;;; Location substrate: what "being at a location" means for any movable object.  This file
;;; owns the mobile-object type composition and the (has-location ...) relation, declared
;;; identically by every tech file that reads or writes it -- box, jammer, walkability,
;;; ladder, and beam-direct -- so consumers nest-include this file instead of each
;;; re-declaring the same union and relation.
;;;
;;; PROVIDES:
;;;   type     : mobile-object (either agent box jammer connector fan tray stationary-mine axe)
;;;              --  what can occupy
;;;              a location; subtypes absent from the problem's own define-types resolve to
;;;              nil, a no-op
;;;   relation : (has-location mobile-object $location)
;;;              (departing agent)  --  true only inside MOVE's effect (-mobility-action's
;;;              DEPART!), while the agent has left its place but not yet arrived; its body
;;;              then blocks no beam (-beam-occlusion).  No finished state holds it
;;;              (standing-clear agent)  --  the agent stands on its plate out of the way of
;;;              the beams over it (told by D, 2026-12-14); set by step's SHIFT-STANCE, read by
;;;              -beam-occlusion, removed by -configuration-transition's
;;;              APPLY-AGENT-CONFIGURATION! whenever the agent changes place or support

(include-tech -physical-init-checks)

(in-package :ww)


(define-optional-types agent)


(define-types
  mobile-object (either agent box jammer connector fan tray stationary-mine axe))  ;what can be at a location


(define-dynamic-relations
  (has-location mobile-object $location)
  (departing agent)  ;only within a MOVE
  (standing-clear agent))  ;on a plate, out of the beams' way
