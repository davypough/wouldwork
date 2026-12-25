;;; Filename: -pickup.lisp

;;; Pickup substrate: whether an agent may pick up a carried object -- empty-handed,
;;; the object's location reachable from the agent's own, and the object's resting
;;; elevation no more than *PICKUP-REACH-LIMIT* above the agent's standing elevation nor
;;; more than *VERTICAL-REACH-LIMIT* below it.  Picking up reaches higher than setting down
;;; (tested by D in holding-the-trigger; D, 2026-12-09: not as high as the top of two
;;; stacked boxes).  An object resting on a held tray is the exception, at most
;;; *VERTICAL-REACH-LIMIT* above: an agent on the ground cannot take it (told by D,
;;; 2026-12-09).  A tray supports things only while held, so resting on one is the whole
;;; test.  Shared by every carried-object
;;; technology's pickup action: box, jammer, and beam-relay.  Each caller still binds
;;; its own agent/object has-location facts locally (needed downstream for its own
;;; message and effect), and box alone adds its own check on top of this, since only box is
;;; itself a valid support for another object: an agent on a box prevents its being lifted.
;;;
;;; REQUIRES:
;;;   types     : agent, location
;;;   nested    : -vertical (base); -support-elevation
;;;               (*pickup-reach-limit*, *vertical-reach-limit*,
;;;               within-agent-pickup-reach); -holding (cargo, holding);
;;;               -interaction-policy (object-manipulation-allowed);
;;;               -reachability (reachable)
;;; PROVIDES:
;;;   query     : pickup-clear  --  true when ?agent, currently at ?a-location, may
;;;               pick up ?object, currently at ?object-location
;;;               pickup-lift  --  extra reach at this moment; 0 unless overridden

(include-tech -vertical)
(include-tech -support-elevation)
(include-tech -holding)
(include-tech -interaction-policy)
(include-tech -reachability)

(in-package :ww)


(define-optional-types tray)


(define-query pickup-clear (?agent agent ?a-location location ?object cargo ?object-location location)
  (and (object-manipulation-allowed ?agent ?object)
       (not (bind (holding ?agent $any-held-object)))
       (reachable ?agent ?object-location ?a-location)
       (do (assign $upper-limit *pickup-reach-limit*)
           (if (and (bind (on ?object $support))
                    (tray $support))
             (assign $upper-limit *vertical-reach-limit*))
           (within-agent-pickup-reach ?agent (base ?object)
                                      (+ $upper-limit (pickup-lift ?agent))))))


(define-query pickup-lift (?agent agent)
  ;; An overridable seam: how much higher than from where it stands ?AGENT reaches now.
  ;; jump-pickup redefines it for a rider whose carrier is jumping.
  (do ?agent 0))
