;;; Filename: problem-stream-ride-plate-test.lisp

;;; Riding a wall stream in from its side to a plate at its end.  An agent swept from in
;;; front of the blower and one stepping in from the side both end on the plate, unless
;;; another object is already on it (told by D, 2026-12-10; Differs 19).
;;;
;;; Two lanes, split by LANE-SEPARATOR, each with an uncontrolled wall blower aimed down the
;;; lane from (x,20) to its end (x,4), where a plate lies; the boundary at y 24 is each
;;; stream's backstop.  Each agent stands beside its stream at (x-4,20).  Walls at y 4 run from
;;; each side of the stream's end to the lane's walls, so the only way to the end is through
;;; the stream: walking round its front would end on the ground, as walking always does.
;;;
;;; Plate lane (x 0-12).  PLATE-A is clear, so AGENT1 stepping into the stream lands on it.
;;; Box lane (x 12-24).  BOX-B already rests on PLATE-B, so AGENT2 riding in lands on the
;;; ground beside it.
;;;
;;; Expected minimum path length: one -- AGENT1 rides onto PLATE-A.  When a ride ended on the
;;; ground, AGENT1 had to step onto the plate afterward.

(in-package :ww)


(ww-set *problem-name* stream-ride-plate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (swept-a dest-a side-a swept-b dest-b side-b)
  wall-blower (blower-a blower-b)
  pressure-plate (plate-a plate-b)
  box (box-b)
  wall (lane-separator cap-a1 cap-a2 cap-b1 cap-b2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech step)
(include-tech box)
(include-tech wall-blower)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall
    ((0 0) (24 0) (24 24) (0 24) (0 0)))
  (wall-segment> lane-separator 12 0 12 24)
  (wall-segment> cap-a1 0 4 9/2 4)
  (wall-segment> cap-a2 15/2 4 12 4)
  (wall-segment> cap-b1 12 4 33/2 4)
  (wall-segment> cap-b2 39/2 4 24 4)
  ;; Plate lane.
  (location-coords> swept-a 6 20)
  (location-coords> dest-a 6 4)
  (location-coords> side-a 2 20)
  (has-position blower-a swept-a)
  (aimed-at blower-a dest-a)
  (has-position plate-a dest-a)
  (has-location agent1 side-a)
  ;; Box lane.
  (location-coords> swept-b 18 20)
  (location-coords> dest-b 18 4)
  (location-coords> side-b 14 20)
  (has-position blower-b swept-b)
  (aimed-at blower-b dest-b)
  (has-position plate-b dest-b)
  (has-location box-b dest-b)
  (on box-b plate-b)
  (has-location agent2 side-b))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim stream-ride-plate-landings
  ;; Both streams run.  AGENT1 cannot ride in to the ground at DEST-A, since PLATE-A is
  ;; clear, but rides onto PLATE-A; AGENT2 rides in to the ground at DEST-B.
  (member '(blowing blower-a) (list-database (problem-state.idb *start-state*))
          :test #'equal)
  (member '(blowing blower-b) (list-database (problem-state.idb *start-state*))
          :test #'equal)
  (not (funcall 'one-step-walkable *start-state* 'agent1 'side-a 'dest-a))
  (funcall 'one-step-walkable *start-state* 'agent2 'side-b 'dest-b)
  (equal (funcall 'stream-ride-transitions *start-state* 'agent1 '(side-a ground))
         '((ride (side-a ground) nil (dest-a plate-a))))
  (null (funcall 'stream-ride-transitions *start-state* 'agent2 '(side-b ground))))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation stream-ride-plate-ground-only stream-ride-landing
  (?agent agent ?destination ?level)
  (do ?agent ?destination ?level nil)
  "Never lands a ride on a plate, as before the fix: AGENT1 rides in to the ground, failing
   the landings claim.")


;;;; GOAL ;;;;


(define-goal
  (on agent1 plate-a))
