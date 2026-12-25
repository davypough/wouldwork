;;; Filename: jump-pickup.lisp

;;; Picking cargo up at the top of a carrier's jump (told by D, 2026-12-22: cloud-bouncer's box1
;;; and box2; for any cargo).  An agent standing on a tray that another agent holds, directly or
;;; on boxes stacked on it, is raised *JUMP-IN-PLACE-HEIGHT* while the holder jumps in place
;;; (JUMP-FOR-ANOTHER, -jump-for-another).  Up there it reaches as far above itself as from a
;;; standstill, so in all it can pick up what is *JUMP-IN-PLACE-HEIGHT* plus the usual limit
;;; above where it stands.
;;;
;;; The plan lists two actions, the holder's jump and then the rider's ordinary pickup, whose
;;; reach PICKUP-CLEAR extends by PICKUP-LIFT.  So every action that uses PICKUP-CLEAR gains
;;; the reach, with its own effects: box, tray, connector, jammer, axe and fan alike.  A fan on
;;; wall gears is reached by another rule and does not.
;;;
;;; Not counted: the agent's own jump, which D has not reported reaching anything.
;;;
;;; REQUIRES:
;;;   types     : agent; box and tray are declared optional here
;;;   nested    : -jump-for-another (jumping); -pickup (the pickup-lift seam overridden here);
;;;               -support-elevation (*jump-in-place-height*); -support-occupancy (on);
;;;               -holding (holding)
;;; PROVIDES:
;;;   queries   : pickup-lift -- overrides -pickup's seam; tray-carrier

(include-tech -jump-for-another)
(include-tech -pickup)
(include-tech -support-elevation)
(include-tech -support-occupancy)
(include-tech -holding)

(in-package :ww)


(define-optional-types box tray)


(define-query pickup-lift (?agent agent)
  (do (assign $carrier (tray-carrier ?agent))
      (if (and $carrier
               (jumping $carrier))
        *jump-in-place-height*
        0)))


(define-query tray-carrier (?rider (either agent box))
  ;; The agent holding the tray ?RIDER rests on, directly or through boxes, or NIL.
  (if (bind (on ?rider $support))
    (if (tray $support)
      (do (bind (holding $holder $support))
          $holder)
      (if (box $support)
        (tray-carrier $support)))))
