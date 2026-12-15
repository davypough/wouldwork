;;; Filename: problem-buzzer-passage-test.lisp

;;; An agent passes a gate that is open only while a buzzer presses its plate, but an AND
;;; gate with its other plate empty does not open from a press (tech/buzzer.lisp rule 5;
;;; escort-mission V1 and V3).
;;;
;;; BUZZER1 shuttles between GATE1 and GATE2 over HALL (4,0), on PLATE1, and SIDE (6,0), on
;;; PLATE2.  PLATE1 alone opens GATE1, between HALL and WEST (0,0); PLATE2 AND PLATE3 open
;;; GATE3, between HALL and NORTH (4,4); PLATE3 lies off the path at NORTH.  AGENT1 stands on
;;; the floor at HALL.  Stepping on PLATE1 opens GATE1 only while the agent stands there, so
;;; WEST is reached only by passing GATE1 during the buzzer's press.  GATE3 stays shut: one
;;; press at a time.
;;;
;;; Expected minimum path length: one -- walk from HALL to WEST through GATE1.

(in-package :ww)


(ww-set *problem-name* buzzer-passage-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (west hall side east north)
  buzzer (buzzer1)
  pressure-plate (plate1 plate2 plate3)
  gate (gate1 gate2 gate3))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gate)
(include-tech walkability)
(include-tech step)
(include-tech buzzer)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> west 0 0)
  (location-coords> hall 4 0)
  (location-coords> side 6 0)
  (location-coords> east 10 0)
  (location-coords> north 4 4)
  (traverse-via hall ((gate1)) west)
  (traverse-via hall () side)
  (traverse-via hall ((gate3)) north)
  (has-position plate1 hall)
  (has-position plate2 side)
  (has-position plate3 north)
  (controls ((plate1)) gate1 normal)
  (controls ((plate2 plate3)) gate3 normal)
  (buzzer-path buzzer1 (west gate1 hall side gate2 east))
  (buzzer-stretch> buzzer1 gate1 gate2)
  (has-location agent1 hall))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim buzzer-passage-start
  ;; GATE1 is closed but momentarily open; GATE3 needs two presses at once, so it is not.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(momentarily-open gate1) facts :test #'equal)
         (not (member '(open gate1) facts :test #'equal))
         (not (member '(momentarily-open gate3) facts :test #'equal))
         (member '(buzzer-stretch> buzzer1 gate1 gate2) facts :test #'equal))))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 west))


;;;; MUTATIONS ;;;;


(define-query-mutation buzzer-presses-nothing buzzer-presses (?plate)
  (do ?plate nil)
  "The buzzer presses no plate, so GATE1 never opens momentarily: the claim fails and WEST is
   unreachable.")
