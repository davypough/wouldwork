;;; Filename: problem-walk-blower-test.lisp

;;; A hand-written walk barred by a fixed wall blower's stream.  A walk clause may name gears
;;; and fixed blowers alike, as a stairway clause may (Differs 17); the walk passes while the
;;; blower is off.
;;;
;;; No coordinates: the walk from NEAR to FAR is written across the stream of WALL-BLOWER1,
;;; which PLATE1 at PLATE-SITE alone turns on.  AGENT2 stands on PLATE1, so the stream runs.
;;; AGENT1 at NEAR must wait until AGENT2 steps off.
;;;
;;; Expected minimum path length: two -- AGENT2 steps off PLATE1, then AGENT1 walks to FAR.
;;; Before the fix the spec was refused at loading.

(in-package :ww)


(ww-set *problem-name* walk-blower-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (near far plate-site swept stream-end)
  wall-blower (wall-blower1)
  pressure-plate (plate1))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech step)
(include-tech wall-blower)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position wall-blower1 swept)
  (aimed-at wall-blower1 stream-end)
  (has-position plate1 plate-site)
  (controls ((plate1)) wall-blower1 normal)
  (traverse-via near ((wall-blower1)) far)
  (has-location agent1 near)
  (has-location agent2 plate-site)
  (on agent2 plate1))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim walk-blower-stream-runs
  ;; AGENT2's weight runs the stream at the start.
  (member '(blowing wall-blower1) (list-database (problem-state.idb *start-state*))
          :test #'equal))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 far))
