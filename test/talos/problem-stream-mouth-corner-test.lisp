;;; Filename: problem-stream-mouth-corner-test.lisp

;;; A stream's end on a grid corner.  A location on the front edge of a stream's band belongs
;;; to the side outside the band, both mid-line and where another grid line crosses the edge
;;; there (leap-of-faith, 2026-12-11: its plate sits at its blower's aimed-at end, on the
;;; grid line of a wall end).
;;;
;;; One lane (x 0-12, y 0-24).  BLOWER1, uncontrolled and so always running, blows from
;;; SWEPT (6,20) down to MOUTH (6,4).  CAP1 and CAP2 along y 4 leave only the stream's width
;;; open, so MOUTH lies on the band's front edge.  STUB, a short wall from (6,0) to (6,2),
;;; puts a grid line along x 6, through MOUTH.  AGENT1 starts at SOUTH (2,2), south of the
;;; caps, on MOUTH's side of the band edge.
;;;
;;; Expected minimum path length: one -- AGENT1 walks from SOUTH to MOUTH.  Before the fix
;;; the spec was refused at loading: MOUTH's zone was called ambiguous.

(in-package :ww)


(ww-set *problem-name* stream-mouth-corner-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (swept mouth south)
  wall-blower (blower1)
  wall (cap1 cap2 stub))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech wall-blower)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall
    ((0 0) (12 0) (12 24) (0 24) (0 0)))
  (wall-segment> cap1 0 4 9/2 4)
  (wall-segment> cap2 15/2 4 12 4)
  (wall-segment> stub 6 0 6 2)
  (location-coords> swept 6 20)
  (location-coords> mouth 6 4)
  (location-coords> south 2 2)
  (has-position blower1 swept)
  (aimed-at blower1 mouth)
  (has-location agent1 south))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim stream-mouth-corner-outside
  ;; The stream runs, MOUTH is reached from SOUTH, and SWEPT, inside the running band, is
  ;; not.
  (member '(blowing blower1) (list-database (problem-state.idb *start-state*))
          :test #'equal)
  (funcall 'one-step-walkable *start-state* 'agent1 'south 'mouth)
  (not (funcall 'one-step-walkable *start-state* 'agent1 'south 'swept)))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 mouth))
