;;; Filename: box.lisp

;;; Box technology: a carryable, stackable support.  An agent can pick up a box within the
;;; fixed vertical reach limit and put a held box on reachable ground, a plate, or a clear
;;; box top.  Whatever rests on a box picked up drops onto what the box was resting on, or to
;;; the ground (told by D, 2026-12-10); only an agent on it holds it down.  A box
;;; is movable cargo that occupies its support via the (on ...) relation; it has no derived
;;; state of its own.  Agent jumping and support changes belong to the separate jump technology.
;;;
;;; REQUIRES:
;;;   types     : agent, location; plate comes from nested -plate-types and box is
;;;               declared optional here
;;;   nested    : -propagation (propagate-changes!, the master driver this file's effects
;;;               call);
;;;               -placement (placement-reachable, placement-options, place-held-object!,
;;;               reach policy, and vertical/support geometry);
;;;               -reachability (identity-default reachable, overridden by reachability);
;;;               -pickup (pickup-clear, shared with jammer and beam-relay)
;;;   driver    : propagate-changes! (master), nested above rather than assumed from a peer
;;; PROVIDES:
;;;   types     : box -- declared optional here
;;;   actions   : pickup-box, put-box
;;;   update    : drop-box-load! -- moves what rests on a lifted box onto the box's support
;;;   expander  : lifted-box-rider-variants (-support-settling), registered for pickup-box's
;;;               backward search

(include-tech -propagation)
(include-tech -placement)
(include-tech -reachability)
(include-tech -pickup)

(in-package :ww)


(define-optional-types box)


(define-action pickup-box
  ;; What rests on the box does not stop its being lifted, unless that is an agent or
  ;; carries one.  The box's own ON is removed here rather than in DROP-BOX-LOAD!, since
  ;; backward search reads the relations an action changes from its own effect.
  1
  (?agent agent ?box box)
  (and (bind (has-location ?agent $a-location))
       (bind (has-location ?box $box-location))
       (pickup-clear ?agent $a-location ?box $box-location)
       (not (exists (?rider agent)
              (support-dependent-p ?rider ?box nil))))
  (">" ?agent "picks up" ?box "at" $box-location "from" $a-location)
  (assert (holding ?agent ?box)
          (not (has-location ?box $box-location))
          (if (bind (on ?box $support))
            (do (not (on ?box $support))
                (drop-box-load! ?box $support))
            (drop-box-load! ?box nil))
          (finally (propagate-changes!))))


(define-update drop-box-load! (?box box ?support)
  ;; Whatever rests on ?BOX, with anything on it in turn, takes ?BOX's place on ?SUPPORT, or
  ;; drops to the ground if ?SUPPORT is NIL or will not take it (a mine takes only a box).
  (doall (?rider support-occupant)
    (if (on ?rider ?box)
      (do (not (on ?rider ?box))
          (if (and ?support
                   (cleartop ?support ?rider))
            (on ?rider ?support))))))


(define-action put-box
  ;; Place a held box on the ground or on a clear support at a reachable location (including
  ;; the agent's own): one successor per legal placement-options result.  Each destination is
  ;; gated by manual reach -- its resting level may be no more than
  ;; *VERTICAL-REACH-LIMIT* above the agent's own base; lower placements are unrestricted.
  1
  (?agent agent ?box box ?location location)
  (and (holding ?agent ?box)
       (bind (has-location ?agent $a-location))
       (placement-reachable ?agent ?location $a-location)
       (assign $places (placement-options ?agent ?location ?box)))
  (">" ?agent "puts" ?box "on" $place "at" ?location)
  (ww-loop for $placement-option in $places
           do (assert (assign $place $placement-option)
                      (place-held-object! ?agent ?box ?location $placement-option)
                      (finally (propagate-changes!)))))


(register-predecessor-leaf-expander 'pickup-box 'lifted-box-rider-variants)
