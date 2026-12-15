;;; Filename: problem-plate-stance-test.lisp

;;; An agent on a plate a beam passes over may stand in the beam or clear of it, keeping the
;;; plate pressed; off the plate, at the plate's location, it never blocks (told by D,
;;; 2026-12-14; step's SHIFT-STANCE, -beam-occlusion's AGENT-CLEAR-OF-BEAMS).
;;;
;;; TRANSMITTER1's beam to RECEIVER1 passes over PLATE1 at SPOT, where AGENT1 starts on the
;;; floor beside the plate, so RECEIVER1 is lit.  Stepping onto PLATE1 puts the agent in the
;;; beam, unlighting RECEIVER1; SHIFT-STANCE takes it out again.  The goal is PLATE1 pressed
;;; with RECEIVER1 lit.
;;;
;;; Expected minimum path length: two -- step onto PLATE1, then stand clear of the beam.

(in-package :ww)


(ww-set *problem-name* plate-stance-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (spot)
  transmitter (transmitter1)
  receiver (receiver1)
  pressure-plate (plate1)
  hue (red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech beam-direct)
(include-tech step)


;;;; INITIALIZATION ;;;;


(define-init
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (spot) receiver1)
  (has-position plate1 spot)
  (beam-plate plate1)
  (has-location agent1 spot))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim plate-stance-start
  ;; Off the plate, at its location, the agent does not block: RECEIVER1 is lit.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(active receiver1) facts :test #'equal)
         (not (member '(depressed plate1) facts :test #'equal)))))


;;;; GOAL ;;;;


(define-goal
  (and (depressed plate1)
       (active receiver1)))
