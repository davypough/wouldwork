;;; Filename: problem-buzzer-split-test.lisp

;;; A gate closing inside a buzzer's stretch leaves the buzzer on the side the agent
;;; chooses (tech/buzzer.lisp rule 4; escort-mission V7).  The closing leaves it unsettled,
;;; and TIME-BUZZER picks one of the two stretches.
;;;
;;; BUZZER1's path runs WEST (0,0), GATE1, MID (4,0), EAST (8,0).  GATE1 is open while BOX2
;;; rests on PLATE1 at SIDE (4,4), where AGENT1 stands, so the buzzer ranges over the whole
;;; path.  The goal is the buzzer held east of GATE1.
;;;
;;; Expected minimum path length: two -- pick BOX2 up (GATE1 closes), then time the buzzer
;;; to stay east of GATE1.

(in-package :ww)


(ww-set *problem-name* buzzer-split-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (west mid east side)
  buzzer (buzzer1)
  pressure-plate (plate1)
  gate (gate1)
  box (box2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gate)
(include-tech box)
(include-tech buzzer)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> west 0 0)
  (location-coords> mid 4 0)
  (location-coords> east 8 0)
  (location-coords> side 4 4)
  (has-position plate1 side)
  (controls ((plate1)) gate1 normal)
  (has-location box2 side)
  (on box2 plate1)
  (buzzer-path buzzer1 (west gate1 mid east))
  (buzzer-stretch> buzzer1 path-start path-end)
  (has-location agent1 side))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim buzzer-split-start
  ;; GATE1 is open, so the buzzer ranges over the whole path, settled.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(open gate1) facts :test #'equal)
         (member '(buzzer-stretch> buzzer1 path-start path-end) facts :test #'equal)
         (not (find 'buzzer-unsettled facts :key #'first)))))


;;;; GOAL ;;;;


(define-goal
  (buzzer-stretch> buzzer1 gate1 path-end))
