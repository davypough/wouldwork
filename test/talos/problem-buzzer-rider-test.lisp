;;; Filename: problem-buzzer-rider-test.lisp

;;; A buzzer's stretch widens when a gate opens, takes a box hovering over a floor blower
;;; in it, and gives the box up to the agent from the ground (tech/buzzer.lisp rules 3, 6
;;; and 7; escort-mission V2).
;;;
;;; BUZZER1's path runs WEST (0,0), GATE1, BLOWER-SPOT (4,0), MID (8,0), EAST (12,0); it
;;; starts between the path's west end and GATE1, which only PLATE1 at EAST opens.  BOX1
;;; hovers at HOVER, 4 m above BLOWER-SPOT, in FLOOR-BLOWER1's stream.  AGENT1 stands at
;;; EAST holding BOX2.  Putting BOX2 on PLATE1 opens GATE1 and makes EAST a stop, so the
;;; stretch becomes PATH-START..EAST: the buzzer takes BOX1, and AGENT1 takes it off at MID.
;;;
;;; Expected minimum path length: three -- put BOX2 on PLATE1, walk to MID, take BOX1 off.

(in-package :ww)


(ww-set *problem-name* buzzer-rider-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (west blower-spot hover mid east)
  buzzer (buzzer1)
  pressure-plate (plate1)
  gate (gate1)
  floor-blower (floor-blower1)
  box (box1 box2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gate)
(include-tech box)
(include-tech floor-blower)
(include-tech walkability)
(include-tech buzzer)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> west 0 0)
  (location-coords> blower-spot 4 0)
  (location-coords> hover 4 0 4)
  (location-coords> mid 8 0)
  (location-coords> east 12 0)
  (traverse-via east () mid)
  (has-position plate1 east)
  (controls ((plate1)) gate1 normal)
  (has-position floor-blower1 blower-spot)
  (aimed-at floor-blower1 hover)
  (has-location box1 hover)
  (buzzer-path buzzer1 (west gate1 blower-spot mid east))
  (buzzer-stretch> buzzer1 path-start gate1)
  (has-location agent1 east)
  (holding agent1 box2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim buzzer-rider-start
  ;; GATE1 is closed, so the buzzer stays west of it and BOX1 hovers untaken.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(buzzer-stretch> buzzer1 path-start gate1) facts :test #'equal)
         (member '(has-location box1 hover) facts :test #'equal)
         (not (find 'buzzer-rider facts :key #'first))
         (not (find 'buzzer-unsettled facts :key #'first)))))


;;;; GOAL ;;;;


(define-goal
  (holding agent1 box1))
