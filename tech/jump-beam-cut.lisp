;;; Filename: jump-beam-cut.lisp

;;; Passing a gate while another agent's jump cuts a beam (agreed with D, 2026-12-22, for
;;; cloud-bouncer's gate1).  A receiver goes dark as soon as its beam is cut, and takes some
;;; seconds to light again (told by D: about 4 s).  So when one agent, jumping in place, cuts
;;; a beam for a moment, a gate that the darkness opens stays open long enough for another
;;; agent waiting near it to walk through.
;;;
;;; Time is not modelled.  An agent counts as waiting near the gate when a single walk leads
;;; from its location through the gate, every other obstacle on the way being clear; one that
;;; would have to cross from farther off is not offered the passage.  The passing agent takes
;;; its tray and the tray's load, as in JUMP-IN-PLACE.  When it has passed, the receiver lights
;;; again and the gate closes.  A beam that something keeps cut needs none of this: its gate is
;;; simply open.
;;;
;;; The plan lists two actions, the jump (JUMP-FOR-ANOTHER, -jump-for-another) and then the
;;; passage.  A ghost is never offered the passage: its recording cannot depend on a live
;;; agent's jump, and only one ghost agent exists.
;;;
;;; Not modelled: an agent slipping through a gate its own jump opens from another place, and
;;; a beam cut by something merely passing through it.
;;;
;;; REQUIRES:
;;;   types     : agent, location, gate, transmitter, receiver
;;;   nested    : jump-in-place (jump-in-place-receivers, jump-in-place-moves,
;;;               jump-in-place-route); -jump-for-another (jumping, and the jump-meets-beam
;;;               seam overridden here); beam-direct (beam-via, fixed-beam-elevation-at);
;;;               -recording-shadow-policy (recording-shadow-object); -placement
;;;               (stream-drop-location); -mobility-action (carry-along-route!); -gate (open)
;;; PROVIDES:
;;;   queries   : other-jump-receivers; jump-meets-beam -- overrides -jump-for-another's seam
;;;   action    : pass-gate-during-jump

(include-tech jump-in-place)
(include-tech -jump-for-another)
(include-tech beam-direct)
(include-tech -recording-shadow-policy)

(in-package :ww)


(define-action pass-gate-during-jump
  1
  (?agent agent)
  (and (not (recording-shadow-object ?agent))
       (bind (has-location ?agent $location))
       (not (bind (on ?agent $support)))
       (not (stream-drop-location $location))
       (assign $receivers (other-jump-receivers ?agent))
       $receivers
       (assign $moves (jump-in-place-moves ?agent $location $receivers))
       $moves)
  (">" ?agent "goes through" $gate "to" $destination "while another's jump cuts its beam")
  (ww-loop for ($gate $destination) in $moves
           do (assert (open $gate)  ;for the passage only; the final propagation closes it
                      (assign $route (jump-in-place-route ?agent $gate $destination))
                      (if $route
                        (carry-along-route! ?agent (list $destination 'ground) $route)
                        (inconsistent-state))
                      (finally (propagate-changes!)))))


(define-query other-jump-receivers (?agent agent)
  ;; The lit receivers that some agent other than ?AGENT, now jumping, darkens.
  (do (assign $receivers nil)
      (doall (?jumper agent)
        (if (and (different ?jumper ?agent)
                 (jumping ?jumper)
                 (bind (has-location ?jumper $place)))
          (ww-loop for $receiver in (jump-in-place-receivers ?jumper $place)
                   do (pushnew $receiver $receivers))))
      $receivers))


(define-query jump-meets-beam (?agent agent ?location location)
  ;; Whether ?AGENT's body, jumping at ?LOCATION, passes the height of a fixed beam over it,
  ;; lit or not: only ?AGENT's own body is read, so a recording replays alone.
  (exists (?transmitter transmitter)
    (exists (?receiver receiver)
      (and (bind (beam-via ?transmitter $locations ?receiver))
           (member ?location $locations)
           (assign $elevation (fixed-beam-elevation-at ?transmitter ?location ?receiver))
           (<= (base ?agent) $elevation)
           (<= $elevation (+ (top ?agent) *jump-in-place-height*))))))
