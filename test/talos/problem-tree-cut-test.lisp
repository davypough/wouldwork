;;; Filename: problem-tree-cut-test.lisp

;;; An axe on a plate neither presses it nor stops a buzzer; held, it cuts down a tree for
;;; good, which then neither blocks a beam nor stops the buzzer (tech/axe.lisp, tree.lisp).
;;;
;;; BUZZER1's path runs WEST (0,0), PLATE-SPOT (4,0), TREE-SPOT (8,0), EAST (12,0).  AXE1
;;; rests on PLATE1 at PLATE-SPOT, where AGENT1 stands on the floor.  TREE1 stands at
;;; TREE-SPOT, stopping the buzzer and blocking TRANSMITTER1's beam to RECEIVER1, which
;;; passes over it at 2 m, above the agent's head.  The goal is RECEIVER1 lit and the
;;; buzzer free along the whole path.
;;;
;;; Expected minimum path length: three -- pick up AXE1, walk to TREE-SPOT, cut TREE1 down.

(in-package :ww)


(ww-set *problem-name* tree-cut-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (west plate-spot tree-spot east)
  pressure-plate (plate1)
  axe (axe1)
  tree (tree1)
  buzzer (buzzer1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech beam-direct)
(include-tech walkability)
(include-tech axe)
(include-tech tree)
(include-tech buzzer)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> west 0 0)
  (location-coords> plate-spot 4 0)
  (location-coords> tree-spot 8 0)
  (location-coords> east 12 0)
  (traverse-via plate-spot () tree-spot)
  (has-position plate1 plate-spot)
  (has-location axe1 plate-spot)
  (on axe1 plate1)
  (has-position tree1 tree-spot)
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (has-elevation transmitter1 2)
  (has-elevation receiver1 2)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (tree-spot) receiver1)
  (buzzer-path buzzer1 (west plate-spot tree-spot east))
  (buzzer-stretch> buzzer1 path-start tree-spot)
  (has-location agent1 plate-spot))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim tree-cut-start
  ;; The axe neither presses PLATE1 (too light) nor stops the buzzer; TREE1 stops it and
  ;; blocks the beam.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (not (member '(depressed plate1) facts :test #'equal))
         (member '(buzzer-stretch> buzzer1 path-start tree-spot) facts :test #'equal)
         (not (member '(active receiver1) facts :test #'equal)))))


;;;; GOAL ;;;;


(define-goal
  (and (active receiver1)
       (buzzer-stretch> buzzer1 path-start path-end)))
