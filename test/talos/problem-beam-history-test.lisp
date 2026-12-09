;;; Filename: problem-beam-history-test.lisp

;;; Two beam arrangements that each hold themselves in place: the one that came first stays
;;; (D, seen in the game's intersect level, 2026-11-10).
;;;
;;; A fixed blue beam runs north along x = 0.  Connector1, put down at RED-SITE, is fed by
;;; RED-SOURCE through a beam that crosses blue at (0,5), and beams to WEST-RECEIVER through
;;; a crossing at (0,3/2), nearer blue's source.  Either
;;;   dark: blue runs up to (0,5) and cuts the red feed, so connector1 sends no beam; or
;;;   lit:  connector1's beam to WEST-RECEIVER cuts blue at (0,3/2), so the feed is clear.
;;; Blue is there first, so connector1 is dark when put down and GATE1, held open by
;;; EAST-RECEIVER, stays closed.  The agent must stand in the blue beam at BLUE-SITE, which
;;; lights connector1; it stays lit, and GATE1 open, after the agent leaves.
;;;
;;; Expected minimum path length: five -- pick up connector1, select its three termini, put
;;; it down, walk to BLUE-SITE, and walk through GATE1 to FAR-SITE.

(in-package :ww)


(ww-set *problem-name* beam-history-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 6)

(setf *expected-min-length* 5)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (red-site blue-site far-site)
  gate (gate1)
  connector (connector1)
  transmitter (blue-source red-source)
  receiver (blue-receiver west-receiver east-receiver)
  hue (blue red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech gate)
(include-tech beam-direct)
(include-tech beam-relay)
(include-tech beam-crossing)
(include-tech walkability)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 red-site)
  (has-location connector1 red-site)
  (has-chroma blue-source blue)
  (has-chroma blue-receiver blue)
  (has-chroma red-source red)
  (has-chroma west-receiver red)
  (has-chroma east-receiver red)
  (coupled blue-source blue-receiver)
  (beam-via blue-source (blue-site) blue-receiver)
  (los-via red-site () red-source)
  (los-via red-site () west-receiver)
  (los-via red-site () east-receiver)
  (controls ((east-receiver)) gate1 normal)
  (traverse-via red-site () blue-site)
  (traverse-via red-site ((gate1)) far-site)
  (location-coords> red-site 5 2)
  (location-coords> blue-site 0 1/2)
  (location-coords> far-site 5 -3)
  (apparatus-coords> blue-source 0 0)
  (apparatus-coords> blue-receiver 0 10)
  (apparatus-coords> red-source -5 8)
  (apparatus-coords> west-receiver -5 1)
  (apparatus-coords> east-receiver 10 2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 far-site))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation standing-beams-forgotten standing-beam-crossings ()
  nil
  "Settles the crossings from the positions alone, ignoring the beams already there.  The
   five-step expectation must fail.")
