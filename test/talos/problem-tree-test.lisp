;;; Filename: problem-tree-test.lisp

;;; A standing tree stops a buzzer and blocks a beam over its location; a felled tree does
;;; neither (tech/tree.lisp rules 1 and 3).
;;;
;;; TREE1 stands at SPOT1 and TREE2 lies felled at SPOT2, both on BUZZER1's path, which runs
;;; WEST (0,0), SPOT1 (4,0), MID (8,0), SPOT2 (12,0), EAST (16,0).  TRANSMITTER1's beam to
;;; RECEIVER1 passes over SPOT1, TRANSMITTER2's to RECEIVER2 over SPOT2.  The buzzer starts
;;; between SPOT1 and the path's east end: TREE1 stops it, TREE2 does not split its stretch.
;;;
;;; Expected minimum path length: zero -- RECEIVER2 is lit at the start.

(in-package :ww)


(ww-set *problem-name* tree-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 1)

(setf *expected-min-length* 0)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (west spot1 mid spot2 east)
  tree (tree1 tree2)
  buzzer (buzzer1)
  transmitter (transmitter1 transmitter2)
  receiver (receiver1 receiver2)
  hue (red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech beam-direct)
(include-tech tree)
(include-tech buzzer)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> west 0 0)
  (location-coords> spot1 4 0)
  (location-coords> mid 8 0)
  (location-coords> spot2 12 0)
  (location-coords> east 16 0)
  (has-position tree1 spot1)
  (has-position tree2 spot2)
  (felled tree2)
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (has-chroma transmitter2 red)
  (has-chroma receiver2 red)
  (coupled transmitter1 receiver1)
  (coupled transmitter2 receiver2)
  (beam-via transmitter1 (spot1) receiver1)
  (beam-via transmitter2 (spot2) receiver2)
  (buzzer-path buzzer1 (west spot1 mid spot2 east))
  (buzzer-stretch> buzzer1 spot1 path-end)
  (has-location agent1 west))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim tree-standing-and-felled
  ;; TREE1 blocks its beam and stops the buzzer; TREE2 does neither.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (not (member '(active receiver1) facts :test #'equal))
         (member '(active receiver2) facts :test #'equal)
         (member '(buzzer-stretch> buzzer1 spot1 path-end) facts :test #'equal)
         (not (find 'buzzer-unsettled facts :key #'first)))))


;;;; GOAL ;;;;


(define-goal
  (active receiver2))
