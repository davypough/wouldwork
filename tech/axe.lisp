;;; Filename: axe.lisp

;;; Axe technology: a carried, flat tool (escort-mission axe1, class TalosAxe).  Rules told
;;; by D (2026-12-13/14); design agreed by D, 2026-12-14:
;;;
;;;   1. The agent picks it up and puts it down like other cargo, under the same reach and
;;;      placement rules; it rests on the ground, a plate or a box top.
;;;   2. It is too light to press a plate it rests on (told, D, 2026-12-17; was: presses
;;;      it).  -support-occupancy's PLATE-PRESSING-OCCUPANT leaves it out of a plate's weight.
;;;   3. It is small and flat (0.1 m high, told, D, 2026-12-18; was 0): it stops no buzzer
;;;      and holds nothing on top.  It blocks a beam its 0.1 m span covers, so lying on a box
;;;      top it blocks a beam just above the box (told, D, 2026-12-18; was: blocks no beam).
;;;   4. Held, it cuts down a standing tree at the tree's location (tree.lisp's CUT-TREE).
;;;
;;; REQUIRES:
;;;   types     : agent, location
;;;   nested    : -propagation (propagate-changes!); -placement (placement-reachable,
;;;               placement-options, place-held-object!); -reachability (reachable);
;;;               -pickup (pickup-clear)
;;; PROVIDES:
;;;   types     : axe -- declared optional here; joins cargo (-holding), mobile-object
;;;               (-location), support-occupant (-support-occupancy) and vertical-object
;;;               (-vertical, height 1/10) and beam-blocker (-beam-occlusion); not support
;;;   actions   : pickup-axe, put-axe

(include-tech -propagation)
(include-tech -placement)
(include-tech -reachability)
(include-tech -pickup)

(in-package :ww)


(define-optional-types axe)


(define-action pickup-axe
  1
  (?agent agent ?axe axe)
  (and (bind (has-location ?agent $a-location))
       (bind (has-location ?axe $axe-location))
       (pickup-clear ?agent $a-location ?axe $axe-location))
  (">" ?agent "picks up" ?axe "at" $axe-location "from" $a-location)
  (assert (holding ?agent ?axe)
          (not (has-location ?axe $axe-location))
          (if (bind (on ?axe $support))
            (not (on ?axe $support)))
          (finally (propagate-changes!))))


(define-action put-axe
  ;; One successor per legal placement at a reachable location.
  1
  (?agent agent ?axe axe ?location location)
  (and (holding ?agent ?axe)
       (bind (has-location ?agent $a-location))
       (placement-reachable ?agent ?location $a-location)
       (assign $places (placement-options ?agent ?location ?axe)))
  (">" ?agent "puts" ?axe "on" $place "at" ?location)
  (ww-loop for $placement-option in $places
           do (assert (assign $place $placement-option)
                      (place-held-object! ?agent ?axe ?location $placement-option)
                      (finally (propagate-changes!)))))
