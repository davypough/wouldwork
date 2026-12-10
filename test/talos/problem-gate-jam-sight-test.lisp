;;; Filename: problem-gate-jam-sight-test.lisp

;;; Any visible part of a gate can be jammed (told by D, 2026-12-09).  Three gates stand
;;; around SITE, each with a wall half-way to it, and the jammer's top at SITE is 1 high:
;;;
;;;   side-gate (10,-2)-(10,4): side-wall hides it up to y = 2, its middle included, and the
;;;     rest is in sight;
;;;   tall-gate (-10,-3)-(-10,3): low-wall, 3/2 high, hides all of it up to height 2, its
;;;     middle included, and the top half is in sight over the wall;
;;;   hidden-gate (-3,10)-(3,10): high-wall hides all of it, and a jam there is never offered.
;;;
;;; Expected minimum path length: two -- one agent jams side-gate and the other tall-gate.

(in-package :ww)


(ww-set *problem-name* gate-jam-sight-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (site)
  gate (side-gate tall-gate hidden-gate)
  wall (side-wall low-wall high-wall)
  jammer (jammer1 jammer2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech gate)
(include-tech jammer)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 site)
  (has-location agent2 site)
  (holding agent1 jammer1)
  (holding agent2 jammer2)
  (location-coords> site 0 0)
  (gate-segment> side-gate 10 -2 10 4)
  (wall-segment> side-wall 5 -2 5 1)
  (gate-segment> tall-gate -10 -3 -10 3)
  (wall-segment> low-wall -5 -3 -5 3)
  (has-height low-wall 3/2)
  (gate-segment> hidden-gate -3 10 3 10)
  (wall-segment> high-wall -3 5 3 5))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim interval-coverage
  (interval-uncovered-p 0 4 nil 1/2)
  (interval-uncovered-p 0 4 '((0 2)) 1/2)
  (interval-uncovered-p 0 4 '((1 4)) 1/2)
  (interval-uncovered-p 0 4 '((3 4) (0 2)) 1/2)
  (not (interval-uncovered-p 0 4 '((2 5) (-1 3)) 1/2))
  (not (interval-uncovered-p 0 4 '((2 4) (0 2)) 1/2))
  (not (interval-uncovered-p 0 4 '((1/4 2) (9/4 15/4)) 1/2)))


(define-query gate-jam-sight-scenarios-valid ()
  (and
    (open side-gate)
    (open tall-gate)
    (not (open hidden-gate))
    (not (jammer-target-visible-at nil site 1 hidden-gate))
    ;; Only a jammer top above high-wall, 4 high, sees any of hidden-gate.
    (not (jammer-target-visible-at nil site 4 hidden-gate))
    (jammer-target-visible-at nil site 5 hidden-gate)))


(define-goal
  (gate-jam-sight-scenarios-valid))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation gate-seen-only-past-walls gate-part-visible-for-object
  (?view ?crossings ?near-elevation ?gate gate ?policy)
  (do ?near-elevation ?gate ?policy
      (ww-loop for $crossing in ?crossings
               always (and (eql (first $crossing) :gate)
                           (gate-open-for-object ?view (second $crossing)))))
  "Ignores the heights seen over a low wall.  tall-gate can then not be jammed.")
