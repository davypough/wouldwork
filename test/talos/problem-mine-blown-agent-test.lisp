;;; Filename: problem-mine-blown-agent-test.lisp

;;; An agent blown past a live mine.  An active mine kills an agent within range, at rest or
;;; passing (told by D, objects, Mine), so a stream that carries the agent past one kills it
;;; even when it lands out of range (Differs 14).
;;;
;;; WALL-BLOWER1 faces ANCHOR (0,20) and is aimed at DEST (0,4); PLATE1 at PLATE-SITE (10,20)
;;; alone turns it on.  MINE1 rests at MINE-SITE (4,12), range 5: 4 units from the middle of
;;; the stream, but about 8.9 from either end.  AGENT1 stands at ANCHOR, AGENT2 beside PLATE1.
;;; If AGENT2 steps onto PLATE1 while AGENT1 is at ANCHOR, the stream carries AGENT1 past the
;;; mine to DEST, and it dies on the way.  So AGENT1 must first walk aside to SIDE (-6,20).
;;; With no segment geometry, every line from the mine to the stream counts as clear.
;;;
;;; Expected minimum path length: two -- AGENT1 walks to SIDE, then AGENT2 steps onto PLATE1.
;;; When only the landing place was tested, one step would do.

(in-package :ww)


(ww-set *problem-name* mine-blown-agent-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (anchor dest side plate-site mine-site)
  wall-blower (wall-blower1)
  pressure-plate (plate1)
  stationary-mine (mine1))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech step)
(include-tech wall-blower)
(include-tech walkability)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> anchor 0 20)
  (location-coords> dest 0 4)
  (location-coords> side -6 20)
  (location-coords> plate-site 10 20)
  (location-coords> mine-site 4 12)
  (has-position wall-blower1 anchor)
  (aimed-at wall-blower1 dest)
  (has-position plate1 plate-site)
  (controls ((plate1)) wall-blower1 normal)
  (has-location mine1 mine-site)
  (anchored-at mine1 mine-site)
  (los-via dest () mine-site)
  (traverse-via anchor () side)
  (has-location agent1 anchor)
  (has-location agent2 plate-site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim mine-blown-agent-geometry
  ;; Neither end of the stream, nor SIDE, is within the mine's range of 5 (squared
  ;; distances 80, 80 and 164); the stream's middle is.
  (> (+ (* 4 4) (* 8 8)) 25)
  (> (+ (* 10 10) (* 8 8)) 25)
  (funcall 'stationary-mine-leg-dangerous-p 4 12 '(0 20 0 4) 5 nil nil)
  (member '(lethal mine1) (list-database (problem-state.idb *start-state*)) :test #'equal))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation mine-blown-agent-landing-only stationary-mine-kills-blown-agent
  (?mine stationary-mine ?agent agent ?start location ?end location)
  (do ?mine ?agent ?start ?end nil)
  "Tests only where the blown agent lands, as before the fix.  AGENT2 then steps onto
   PLATE1 at once, and the two-step expectation fails.")


;;;; GOAL ;;;;


(define-goal
  (on agent2 plate1))
