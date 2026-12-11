;;; Filename: problem-departure-stream-test.lisp

;;; A stream held off only by the moving agent's own body.  A fixed beam passes over
;;; BEAM-SITE to RECEIVER1, which turns GEARS1, with FAN1 mounted, only while the beam
;;; arrives.  AGENT1 stands at BEAM-SITE holding BOX1, blocks the beam, and so holds the
;;; stream off.  A blower starts as soon as its receiver lights (D, 2026-12-10), so the
;;; agent cannot walk across the stream's path to FAR-SITE: the stream starts as it leaves.
;;; It must first set BOX1 down at BEAM-SITE, where the box keeps the beam blocked.
;;;
;;; Expected minimum path length: two -- put the box down, then walk across.  If the
;;; departing body still held the stream off, one walk would do.

(in-package :ww)


(ww-set *problem-name* departure-stream-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (beam-site far-site swept-site stream-end)
  wall-gears (gears1)
  fan (fan1)
  box (box1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech wall-blower)
(include-tech beam-direct)
(include-tech box)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 beam-site)
  (holding agent1 box1)
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (beam-site) receiver1)
  (has-position gears1 swept-site)
  (aimed-at gears1 stream-end)
  (mounted-on fan1 gears1)
  (controls ((receiver1)) gears1 normal)
  (traverse-via beam-site ((gears1)) far-site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 far-site))


;;;; CHARACTERIZATION ;;;;


(define-test-claim stream-starts-off
  (not (member '(turning gears1) (list-database (problem-state.idb *start-state*))
               :test #'equal)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation departure-only-at-gates route-crosses-gate-or-stream
  (?route)
  (ww-loop for $segment in ?route
           thereis (ww-loop for $item in (third $segment)
                            thereis (gate $item)))
  "Takes the agent's body out of the beams only for a route through a gate, as before the
   fix.  One walk then reaches FAR-SITE, so the two-step expectation must fail.")
