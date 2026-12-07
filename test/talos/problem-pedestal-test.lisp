;;; Filename: problem-pedestal-test.lisp

;;; Pedestal regression on one floor (elevation 0).  pedestal1 stands at ped-site with
;;; tray1 resting on its top, one unit up; agent1 stands on the floor beside it.  The agent
;;; can lift the tray from the pedestal's top, within its vertical reach, and then jump onto
;;; the cleared pedestal, exactly as onto a box top.  Separately, agent2 holds box2 beside
;;; the empty pedestal2 at site2: its placement options include the pedestal's top, and
;;; pedestal2's body occludes a beam passing site2 at elevation 1 but not at 2.
;;;
;;; Expected minimum solution (2 steps): pickup-tray tray1; agent1 jumps onto pedestal1.


(in-package :ww)


(ww-set *problem-name* pedestal-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (ped-site site2)
  pedestal (pedestal1 pedestal2)
  tray (tray1)
  box (box2)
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


(define-query pedestal-scenario-valid ()
  (and (holding agent1 tray1)
       (on agent1 pedestal1)
       (has-location agent1 ped-site)
       (= (base agent1) 1)))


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


(define-goal
  (pedestal-scenario-valid))
