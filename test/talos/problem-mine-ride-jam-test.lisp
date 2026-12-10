;;; Filename: problem-mine-ride-jam-test.lisp

;;; A jammed mine blown out of its jammer's sight is deadly until it comes back into sight,
;;; and an unjammed one is harmless while in sight (told by D, 2026-12-07).  Two lanes, each
;;; with a jammed mine at (0,40) or (100,40), and a plate-run wall blower that carries it 40
;;; units down to y = 0.  The jammers are 20 units east of the middle of each path.
;;;
;;;   Lane 1.  jammer1 sees the mine where it starts and where it stops, but wall1 hides
;;;     y 16 to 24 on the way.  On near-plate at (3,20), agent1 would die.  On far-plate at
;;;     (3,30) it lives: the mine passes just as near, but in jammer1's sight, and the hidden
;;;     stretch is out of range.
;;;   Lane 2.  wall2 hides the start, down to y = 38, so mine2 is deadly there.  It comes into
;;;     jammer2's sight long before it is within range of agent2, which lives on low-plate at
;;;     (103,2).
;;;
;;; Expected minimum path length: three -- agent1 moves to far-site and steps onto far-plate;
;;; agent2 steps onto low-plate.

(in-package :ww)


(ww-set *problem-name* mine-ride-jam-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (anchor1 stop1 near-site far-site jam-site1 anchor2 stop2 low-site jam-site2)
  stationary-mine (mine1 mine2)
  wall-blower (wall-blower1 wall-blower2)
  pressure-plate (near-plate far-plate low-plate)
  jammer (jammer1 jammer2)
  wall (wall1 wall2 blower-wall1 blower-wall2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech walkability)
(include-tech plate)
(include-tech step)
(include-tech wall-blower)
(include-tech jammer)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Lane 1.
  (location-coords> anchor1 0 40)
  (location-coords> stop1 0 0)
  (location-coords> near-site 3 20)
  (location-coords> far-site 3 30)
  (location-coords> jam-site1 20 20)
  (wall-segment> wall1 10 18 10 22)
  (wall-segment> blower-wall1 -2 401/10 2 401/10)
  (has-location mine1 anchor1)
  (anchored-at mine1 anchor1)
  (has-position wall-blower1 anchor1)
  (aimed-at wall-blower1 stop1)
  (has-position near-plate near-site)
  (has-position far-plate far-site)
  (controls ((near-plate) (far-plate)) wall-blower1 normal)
  (has-location agent1 near-site)
  (has-location jammer1 jam-site1)
  (jamming jammer1 mine1)

  ;; Lane 2.
  (location-coords> anchor2 100 40)
  (location-coords> stop2 100 0)
  (location-coords> low-site 103 2)
  (location-coords> jam-site2 120 20)
  (wall-segment> wall2 110 29 110 31)
  (wall-segment> blower-wall2 98 401/10 102 401/10)
  (has-location mine2 anchor2)
  (anchored-at mine2 anchor2)
  (has-position wall-blower2 anchor2)
  (aimed-at wall-blower2 stop2)
  (has-position low-plate low-site)
  (controls ((low-plate)) wall-blower2 normal)
  (has-location agent2 low-site)
  (has-location jammer2 jam-site2)
  (jamming jammer2 mine2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim mine-ride-start
  (not (member '(lethal mine1) (database *start-state*) :test #'equal))
  (member '(lethal mine2) (database *start-state*) :test #'equal))


(define-test-claim mine-hidden-spans
  ;; A mine's leg runs 40 units along x = 0, from y = 40 down to y = 0.  wall1 hides y 16 to
  ;; 24 from (20,20) at any height, and at jammer height too unless it is low.  A viewer 4
  ;; high, above a wall 3 high, sees the mine's top, 1 high, again only where the line has
  ;; not yet come down to the wall.
  (equal (stationary-mine-hidden-spans 20 20 nil '(0 40 0 0) nil '((10 18 10 22 0 4)))
         '((2/5 3/5)))
  (equal (stationary-mine-hidden-spans 20 20 1 '(0 40 0 0) 1 '((10 18 10 22 0 4)))
         '((2/5 3/5)))
  (null (stationary-mine-hidden-spans 20 20 1 '(0 40 0 0) 1 '((10 18 10 22 0 1/2))))
  (null (stationary-mine-hidden-spans 20 20 4 '(0 40 0 0) 1 '((10 18 10 22 0 2))))
  (equal (stationary-mine-hidden-spans 20 20 4 '(0 40 0 0) 1 '((10 18 10 22 0 3)))
         '((2/5 3/5)))
  ;; A wall running aslant crosses some lines high and some low.
  (equal (stationary-mine-hidden-spans 20 20 4 '(0 40 0 0) 1 '((12 18 8 22 0 5/2)))
         '((5/12 1/2))))


;; Which plate agent1 is on is not demanded, so that only the ride check rules out
;; near-plate, one step sooner.
(define-goal
  (and (has-location mine1 stop1)
       (not (lethal mine1))
       (has-location mine2 stop2)
       (not (lethal mine2))))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation mine-ride-ignores-jammers stationary-mine-jammer-hidden-spans
  (?jammer jammer ?mine stationary-mine ?start location ?end location ?leg ?blockers)
  (do ?jammer ?mine ?start ?end ?leg ?blockers
      (list (list 0 1)))
  "Hides the whole ride from every jammer.  Both agents then die on any plate.")


(define-query-mutation mine-ride-always-seen stationary-mine-jammer-hidden-spans
  (?jammer jammer ?mine stationary-mine ?start location ?end location ?leg ?blockers)
  (do ?jammer ?mine ?start ?end ?leg ?blockers
      nil)
  "Shows the whole ride to every jammer.  agent1 then lives on near-plate.")
