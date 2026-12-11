;;; Filename: problem-mine-walk-route-test.lisp

;;; Walking past a mine (stationary-mine.lisp, rule 7; Missing 5 of the technology review).
;;; A mine kills a passing agent within its range and clear sight (told by D), and the
;;; player steers, so a walk is refused only when every route it could take passes through
;;; that reach (D, 2026-12-11).  Two lanes, parted by the wall DIVIDER at x 45.
;;;
;;; Cut lane (x 0-45).  A partition at x 20 leaves one gap, y 8-12.  MINE1 rests at SITE1
;;; (17,10), range 5, so all of the gap is within range and in clear sight.  AGENT1 starts
;;; at WEST1 (3,10), 14 m from the mine, holding JAMMER1; EAST1 (40,10) lies beyond the gap.
;;; Both ends are safe, but the walk between them is refused until JAMMER1 jams the mine.
;;;
;;; Detour lane (x 45-80).  An open room 30 m deep.  MINE2 rests at SITE2 (65,15).  AGENT2
;;; walks from WEST2 (50,15) to EAST2 (77,15).  The straight line runs over the mine, but a
;;; route along the north or south wall stays out of range, so the walk is allowed.
;;;
;;; Expected minimum path length: 3 -- AGENT1 jams MINE1, walks to EAST1; AGENT2 walks to
;;; EAST2.  2 means AGENT1 walked past the live mine; no solution means the detour was
;;; refused.

(in-package :ww)


(ww-set *problem-name* mine-walk-route-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  jammer (jammer1)
  stationary-mine (mine1 mine2)
  wall (divider partition-south partition-north)
  location (west1 site1 east1 west2 site2 east2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech walkability)
(include-tech jammer)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall ((0 0) (80 0) (80 30) (0 30) (0 0)))
  (wall-segment> divider 45 0 45 30)
  (wall-segment> partition-south 20 0 20 8)
  (wall-segment> partition-north 20 12 20 30)
  ;; Cut lane.
  (location-coords> west1 3 10)
  (location-coords> site1 17 10)
  (location-coords> east1 40 10)
  (has-location agent1 west1)
  (holding agent1 jammer1)
  (has-location mine1 site1)
  (anchored-at mine1 site1)
  ;; Detour lane.
  (location-coords> west2 50 15)
  (location-coords> site2 65 15)
  (location-coords> east2 77 15)
  (has-location agent2 west2)
  (has-location mine2 site2)
  (anchored-at mine2 site2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim mine-walk-route-cut-and-detour
  ;; Both mines are live and every end is safe.  Every route through the gap is in MINE1's
  ;; reach; a route round MINE2 is not.
  (member '(lethal mine1) (list-database (problem-state.idb *start-state*)) :test #'equal)
  (member '(lethal mine2) (list-database (problem-state.idb *start-state*)) :test #'equal)
  (every (lambda (location) (funcall 'safe *start-state* location))
         '(west1 east1 west2 east2))
  (null (funcall 'walk-route-safe *start-state* 'west1 'east1 nil))
  (funcall 'walk-route-safe *start-state* 'west2 'east2 nil))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation mine-walk-ends-only walk-route-safe
  (?source location ?destination location ?clause)
  (do ?source ?destination ?clause t)
  "Tests only where a walk stops, as before the fix.  The claim then fails, and AGENT1
   could walk past the live MINE1 in a two-step plan.")


;;;; GOAL ;;;;


(define-goal
  (and (has-location agent1 east1)
       (has-location agent2 east2)))
