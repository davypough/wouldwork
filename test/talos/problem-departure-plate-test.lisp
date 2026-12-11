;;; Filename: problem-departure-plate-test.lisp

;;; A jump straight off a plate through the gate the plate holds open.  The gate closes as
;;; soon as the agent leaves the plate (told by D), whether it steps off or jumps, so the
;;; jump finds the gate closed (Differs 16).
;;;
;;; AGENT1 stands on PLATE1 at LOWER; AGENT2 stands beside it.  PLATE1 alone opens GATE1,
;;; which stands in the jump up LEDGE-EDGE to LEDGE, one level higher.  Leaving PLATE1 closes
;;; GATE1, so AGENT1 must step off and let AGENT2 step on before it jumps from the ground.
;;; (A box would do as well, but whether an agent may set one down on the plate it stands on
;;; is not settled; see Ask, plates.)
;;;
;;; Expected minimum path length: three -- AGENT1 steps off, AGENT2 steps on, AGENT1 jumps to
;;; LEDGE.  When the plate stayed pressed during the jump, the jump alone would do.

(in-package :ww)


(ww-set *problem-name* departure-plate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (lower ledge)
  pressure-plate (plate1)
  gate (gate1)
  edge (ledge-edge))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech step)
(include-tech gate)
(include-tech jump)


;;;; INITIALIZATION ;;;;


(define-init
  (has-elevation ledge 1)
  (has-position plate1 lower)
  (controls ((plate1)) gate1 normal)
  (traverse-via lower ((gate1 ledge-edge)) ledge)
  (has-location agent1 lower)
  (on agent1 plate1)
  (has-location agent2 lower))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim departure-plate-gate-open
  ;; AGENT1's weight holds GATE1 open at the start.
  (member '(open gate1) (list-database (problem-state.idb *start-state*)) :test #'equal))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-update-mutation departure-plate-stays-pressed depart!
  (?agent agent)
  (do (departing ?agent)
      (propagate-changes!)
      (not (departing ?agent)))
  "Takes the departing agent out of the beams but leaves it on its plate, as before the fix.
   AGENT1 then jumps straight off PLATE1 through GATE1, and the three-step expectation fails.")


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 ledge))
