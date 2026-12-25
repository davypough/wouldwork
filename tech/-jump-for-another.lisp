;;; Filename: -jump-for-another.lisp

;;; An agent jumping in place for another agent's benefit (D, 2026-12-22).  The jumper ends where
;;; it began, so its jump is an action of its own that only opens a moment for another agent:
;;; what rides the jumper's tray reaches higher (jump-pickup), or a beam is cut (jump-beam-cut).
;;; With a recorder the jumper is the ghost, and its jump is part of the recording, listed in the
;;; plan like any other ghost action.  The live agent's jump helps nobody: a ghost's recording
;;; cannot depend on it.
;;;
;;; JUMPING holds from the jump until the next action's propagation (LAND-JUMPERS!), so the
;;; agent that uses the jump must act next.  The jump itself does not propagate.
;;;
;;; An agent can jump (JUMP-FOR-ANOTHER-READY) from the ground or a box, a box in a stream
;;; included, but not while itself held up by a stream, nor from a plate, pedestal or tray.  To
;;; spare the search idle jumps, it is offered only to an agent that holds a tray or whose own
;;; body would meet a beam.  Both are facts of its own recorder layer, so a recording that
;;; contains the jump replays alone.
;;;
;;; REQUIRES:
;;;   types     : agent, location; box and tray are declared optional here
;;;   nested    : -propagation (the driver that calls land-jumpers!); -support-occupancy (on);
;;;               -location (has-location, standing-clear); -holding (holding); -placement
;;;               (stream-drop-location); -interaction-policy (jump-usable-by-others)
;;; PROVIDES:
;;;   relation  : (jumping agent)
;;;   queries   : jump-for-another-ready; jump-meets-beam -- a seam, false here, overridden
;;;               by jump-beam-cut
;;;   update    : land-jumpers!
;;;   action    : jump-for-another

(include-tech -propagation)
(include-tech -support-occupancy)
(include-tech -location)
(include-tech -holding)
(include-tech -placement)
(include-tech -interaction-policy)

(in-package :ww)


(define-optional-types box tray)


(define-dynamic-relations
  (jumping agent))  ;in the air until the next action's propagation


(define-action jump-for-another
  1
  (?agent agent)
  (and (bind (has-location ?agent $location))
       (not (jumping ?agent))
       (jump-for-another-ready ?agent $location)
       (or (and (bind (holding ?agent $held))
                (tray $held))
           (jump-meets-beam ?agent $location)))
  (">" ?agent "jumps in place at" $location)
  (assert (jumping ?agent)))


(define-query jump-for-another-ready (?agent agent ?location location)
  (and (jump-usable-by-others ?agent)
       (not (standing-clear ?agent))
       (or (and (bind (on ?agent $support))
                (box $support))
           (and (not (bind (on ?agent $any-support)))
                (not (stream-drop-location ?location))))))


(define-query jump-meets-beam (?agent agent ?location location)
  (do ?agent ?location nil))


(define-update land-jumpers! ()
  (doall (?agent agent)
    (if (jumping ?agent)
      (not (jumping ?agent)))))
