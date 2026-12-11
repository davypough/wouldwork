;;; Filename: problem-mine-jump-top-test.lisp

;;; A jump onto a box beside a live mine.  An agent at elevation 1 is immune to a mine on
;;; the floor (told by D, objects, Mine), so a jump that lands on a box top within the
;;; mine's range is safe, though the floor there is not (Differs 13).
;;;
;;; AGENT1 stands on BOX1 at HOP1 (2,10).  BOX2 is at HOP2 (4,10), across open floor.  MINE1
;;; rests at MINE-SITE (8,10), range 5: 4 units from HOP2, 6 from HOP1, in clear sight of
;;; both.  AGENT1 may jump onto BOX2, but not down to the floor at HOP2.
;;;
;;; Expected minimum path length: one -- the jump.  When the jump was tested against the
;;; floor at HOP2, there was no solution.

(in-package :ww)


(ww-set *problem-name* mine-jump-top-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  box (box1 box2)
  location (hop1 hop2 mine-site)
  stationary-mine (mine1))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech jump)
(include-tech walkability)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall ((0 0) (20 0) (20 20) (0 20) (0 0)))
  (location-coords> hop1 2 10)
  (location-coords> hop2 4 10)
  (location-coords> mine-site 8 10)
  (has-location box1 hop1)
  (has-location box2 hop2)
  (has-location agent1 hop1)
  (on agent1 box1)
  (has-location mine1 mine-site)
  (anchored-at mine1 mine-site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim mine-jump-top-levels
  ;; The mine is live and reaches HOP2's floor but not HOP1's; on a top it reaches neither.
  (member '(lethal mine1) (list-database (problem-state.idb *start-state*)) :test #'equal)
  (null (funcall 'safe *start-state* 'hop2))
  (funcall 'safe *start-state* 'hop1)
  (funcall 'safe-at-level *start-state* 'hop2 1))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation mine-jump-top-floor-only safe-at-level
  (?location location ?level)
  (do ?level
      (not (exists (?m stationary-mine)
             (and (lethal ?m)
                  (mine-endangers ?m ?location nil)))))
  "Tests every landing against the floor, as before the fix.  HOP2 is then unsafe at level
   1, failing the levels claim, and the jump onto BOX2 is refused.")


;;;; GOAL ;;;;


(define-goal
  (on agent1 box2))
