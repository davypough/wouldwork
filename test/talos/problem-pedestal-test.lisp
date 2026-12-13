;;; Filename: problem-pedestal-test.lisp

;;; Pedestal regression on one floor (elevation 0).  pedestal1 stands at ped-site with
;;; tray1 resting on its top, one unit up; agent1 stands on the floor beside it.  The agent
;;; can lift the tray from the pedestal's top, within its vertical reach, and jump onto the
;;; pedestal, in either order: unlike a box top, a pedestal's top holds any number of
;;; occupants, so tray1 resting there does not keep agent1 off it (told by D, 2026-12-12).
;;; Separately, agent2 holds box2 beside the empty pedestal2 at site2: its placement
;;; options include the pedestal's top, and pedestal2's body occludes a beam passing site2
;;; at elevation 1 but not at 2.  And agent3, standing on pedestal3 at site3 holding box3,
;;; sets box3 down beside itself and stays on the pedestal.
;;;
;;; Expected minimum solution (3 steps): pickup-tray tray1 and agent1's jump onto pedestal1
;;; (either order); put-box box3 on pedestal3.


(in-package :ww)


(ww-set *problem-name* pedestal-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3)
  location (ped-site site2 site3)
  pedestal (pedestal1 pedestal2 pedestal3)
  tray (tray1)
  box (box2 box3)
)


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech pedestal)
(include-tech tray)
(include-tech box)
(include-tech jump)
(include-tech -beam-occlusion)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position pedestal1 ped-site)
  (has-location tray1 ped-site)
  (on tray1 pedestal1)
  (has-location agent1 ped-site)

  (has-position pedestal2 site2)
  (has-location agent2 site2)
  (holding agent2 box2)

  (has-position pedestal3 site3)
  (has-location agent3 site3)
  (on agent3 pedestal3)
  (holding agent3 box3)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!))
)


;;;; CHARACTERIZATION ;;;;


(define-test-claim pedestal-support-contract
  (= (funcall (symbol-function 'top) *start-state* 'pedestal2) 1)
  (= (funcall (symbol-function 'base) *start-state* 'tray1) 1)
  (member 'pedestal2
          (funcall (symbol-function 'placement-options) *start-state* 'agent2 'site2 'box2))
  (funcall (symbol-function 'beam-blocker-occludes-location) *start-state* 'site2 1)
  (not (funcall (symbol-function 'beam-blocker-occludes-location) *start-state* 'site2 2)))


(define-test-claim pedestal-top-shared
  ;; tray1 rests on pedestal1, yet its top stays open to agent1, and pedestal3's top, with
  ;; agent3 on it, to box3.
  (funcall (symbol-function 'cleartop) *start-state* 'pedestal1 'agent1)
  (funcall (symbol-function 'cleartop) *start-state* 'pedestal3 'box3))


(define-query pedestal-scenario-valid ()
  (and (holding agent1 tray1)
       (on agent1 pedestal1)
       (has-location agent1 ped-site)
       (= (base agent1) 1)
       (on box3 pedestal3)
       (on agent3 pedestal3)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation pedestal-offers-no-jump-landing jump-landing-support-at
  (?agent agent ?support jump-landing-support ?location location)
  (and (not (pedestal ?support))
       (has-location ?support ?location)
       (or (box ?support)
           (and (tray ?support)
                (bind (holding $holder ?support))
                (different $holder ?agent))))
  "Drops the pedestal branch of the jump landing test, so agent1 can no longer jump onto
   pedestal1 and the problem has no solution.")


(define-query-mutation pedestal-top-holds-one cleartop
  (?support support ?occupant support-occupant)
  (and (or (not (stationary-mine ?support))
           (box ?occupant))
       (not (exists (?other support-occupant)
              (and (different ?other ?occupant)
                   (on ?other ?support)
                   (support-occupancy-conflict-p ?occupant ?other)))))
  "Restores the one-occupant rule on a pedestal's top, so tray1 resting on pedestal1 closes
   it to agent1 and claim pedestal-top-shared fails.")


(define-update-mutation pedestal-placement-drops-agent place-held-object!
  (?agent agent ?object cargo ?location location ?place)
  (if (placement-choice-allowed ?agent ?object ?place)
    (do (assign $riders nil)
        (assign $local nil)
        (if (tray ?object)
          (do (bind (has-location ?agent $holder-location))
              (assign $local (eql $holder-location ?location))
              (assign $riders (tray-release-riders ?object $local))))
        (not (holding ?agent ?object))
        (has-location ?object ?location)
        (if (tray ?object)
          (relocate-tray-and-riders! ?object ?location))
        (ww-loop for $entry in $riders
          do (assign $rider (first $entry))
             (not (on $rider ?object)))
        (if (not (eql ?place 'ground))
          (do (if (on ?agent ?place)
                (not (on ?agent ?place)))
              (on ?object ?place)))
        (if $local (settle-released-riders! $riders ?location)))
    (inconsistent-state))
  "Drops the agent to the ground when it sets an object down on the pedestal it stands on,
   so agent3 needs a jump back onto pedestal3 and the problem has no solution within 3.")


(define-goal
  (pedestal-scenario-valid))
