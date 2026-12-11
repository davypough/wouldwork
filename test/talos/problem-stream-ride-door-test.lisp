;;; Filename: problem-stream-ride-door-test.lisp

;;; A ride along a wall stream crosses whatever lies across the stream between the place
;;; where the walker steps in and the stream's end.  A closed gate across a stream stops
;;; what it carries (Ask 9); a screen stops everything but an agent or a mine (told by D,
;;; objects, Wall blower).  With the blower off, the same trip is a walk along the stream,
;;; through the same gate or screen.  So the derived walking into a stream's end must ask
;;; for the gate or screen either way (Differs 9).
;;;
;;; Two lanes, split by LANE-SEPARATOR, each with an uncontrolled wall blower aimed down
;;; the lane from (x,20) to (x,4); the boundary at y 24 is each stream's backstop.
;;;
;;; Gate lane (x 0-12).  GATE1, closed, crosses the whole lane at y 12, and so the stream.
;;; AGENT1 stands at SIDE-A (2,20), beside the stream and behind GATE1.  Stepping into the
;;; stream there carries it only to GATE1, so the way to DEST-A needs GATE1 open.
;;;
;;; Screen lane (x 12-24).  SCREEN1 crosses the whole lane at y 12.  AGENT2 stands at SIDE-B
;;; (14,20) holding BOX1.  It may ride through SCREEN1 to DEST-B only empty-handed.
;;;
;;; Expected minimum path length: two -- AGENT2 puts BOX1 down, then goes to DEST-B.  When
;;; a ride ignored the screen, one step would do.

(in-package :ww)


(ww-set *problem-name* stream-ride-door-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (swept-a dest-a side-a swept-b dest-b side-b)
  wall-blower (blower-a blower-b)
  gate (gate1)
  screen (screen1)
  box (box1)
  wall (lane-separator))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech wall-blower)
(include-tech box)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall
    ((0 0) (24 0) (24 24) (0 24) (0 0)))
  (wall-segment> lane-separator 12 0 12 24)
  ;; Gate lane.
  (location-coords> swept-a 6 20)
  (location-coords> dest-a 6 4)
  (location-coords> side-a 2 20)
  (gate-segment> gate1 0 12 12 12)
  (has-position blower-a swept-a)
  (aimed-at blower-a dest-a)
  (has-location agent1 side-a)
  ;; Screen lane.
  (location-coords> swept-b 18 20)
  (location-coords> dest-b 18 4)
  (location-coords> side-b 14 20)
  (screen-segment> screen1 12 12 24 12)
  (has-position blower-b swept-b)
  (aimed-at blower-b dest-b)
  (has-location agent2 side-b)
  (holding agent2 box1))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper stream-ride-door-family (from to)
  "The walking family from FROM to TO, from either TRAVERSE-VIA or TRAVERSE-VIA>."
  (loop for (relation source family destination) in (list-static-db)
        when (and (member relation '(traverse-via traverse-via>))
                  (eq source from)
                  (eq destination to))
          return family))


(define-test-claim stream-ride-asks-for-gate
  ;; Stepping into the stream behind GATE1 reaches DEST-A only through GATE1, and so does
  ;; a walker at the swept location, also behind it.
  (equal (stream-ride-door-family 'side-a 'dest-a) '((gate1)))
  (equal (stream-ride-door-family 'swept-a 'dest-a) '((gate1))))


(define-test-claim stream-ride-asks-for-screen
  ;; Riding through SCREEN1 needs empty hands.
  (equal (stream-ride-door-family 'side-b 'dest-b) '((screen1))))


(define-test-claim stream-ride-blowers-on
  (member '(turning blower-a) (list-database (problem-state.idb *start-state*))
          :test #'equal)
  (member '(turning blower-b) (list-database (problem-state.idb *start-state*))
          :test #'equal))


;;;; GOAL ;;;;


(define-goal
  (has-location agent2 dest-b))
