;;; Filename: problem-stationary-mine-test.lisp

;;; Stationary-mine regression: three isolated lanes on one floor (elevation 0).
;;;
;;; Ride lane (x 0-10).  mine1 is anchored at anchor (0,20), faced by wall-blower1, which
;;; is aimed at plate-site (0,4) and controlled by plate1 there OR plate3 at mid (0,12), on
;;; the stream's path 8 m from both ends.  agent1 starts at start (10,0) with jammer1.
;;; Stepping onto plate3 starts the blower, which carries the mine onto plate1; its weight
;;; then holds the blower on after the agent leaves plate3.  Unjammed, the ride passes mid
;;; within range and kills the agent on plate3, so the 3-step plan (move, step on, step
;;; off) must be rejected by the ride check alone.  Jammed from start, which sees both
;;; the anchor and plate-site, the mine stays inactive through the ride and where it lands.
;;;
;;; Vacated-plate lane (x 20), leap-of-faith's own arrangement.  agent4 starts on plate4
;;; at dest4 (20,4), which alone controls wall-blower4, so the jammed mine4 is carried from
;;; anchor4 (20,20) to dest4 while the initial state is built -- but plate4 holds one
;;; object, so the mine waits on the floor beside agent4.  When agent4 steps off the
;;; plate, the stream pushes the mine onto plate4 before the plate's release can stop the
;;; blower, and its weight holds the blower on.
;;;
;;; Initialization lane (x 37-47).  wall-blower2 is uncontrolled, so it carries mine2 from
;;; anchor2 (40,20) to dest2 (40,4) while the initial state is built: box2, resting on the
;;; mine, rides along; agent2 stands on box3 at mid2 (40,12), on the path, and agent3 on
;;; box4 at near2 (43,4), 3 m from dest2 -- both at elevation 1, above the mine's level, so
;;; neither is killed (else initialization would fail).  mine2 lands on plate2 and stays
;;; lethal: near2, which sees dest2, is unsafe on its floor; hidden2 (37,4), equally near
;;; but with no sightline, is safe.
;;;
;;; Expected minimum solution (6 steps): pickup-jammer jammer1; jam-target mine1 at start;
;;; move agent1 to mid; step agent1 onto plate3; step agent1 off; step agent4 off plate4.


(in-package :ww)


(ww-set *problem-name* stationary-mine-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 6)

(setf *expected-min-length* 6)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3 agent4)
  location (start mid plate-site anchor anchor4 dest4 anchor2 mid2 dest2 near2 hidden2)
  stationary-mine (mine1 mine2 mine4)
  wall-blower (wall-blower1 wall-blower2 wall-blower4)
  pressure-plate (plate1 plate2 plate3 plate4)
  jammer (jammer1 jammer4)
  box (box2 box3 box4)
)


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
  ;; Ride lane.
  (location-coords> start 10 0)
  (location-coords> mid 0 12)
  (location-coords> plate-site 0 4)
  (location-coords> anchor 0 20)
  (has-location agent1 start)
  (has-location jammer1 start)
  (has-location mine1 anchor)
  (anchored-at mine1 anchor)
  (has-position wall-blower1 anchor)
  (aimed-at wall-blower1 plate-site)
  (has-position plate1 plate-site)
  (has-position plate3 mid)
  (controls ((plate1) (plate3)) wall-blower1 normal)
  (traverse-via start () mid)
  (los-via start () anchor)
  (los-via start () plate-site)

  ;; Vacated-plate lane.
  (location-coords> anchor4 20 20)
  (location-coords> dest4 20 4)
  (has-location mine4 anchor4)
  (anchored-at mine4 anchor4)
  (has-position wall-blower4 anchor4)
  (aimed-at wall-blower4 dest4)
  (has-position plate4 dest4)
  (controls ((plate4)) wall-blower4 normal)
  (has-location agent4 dest4)
  (on agent4 plate4)
  (has-location jammer4 dest4)
  (jamming jammer4 mine4)
  (los-via dest4 () anchor4)

  ;; Initialization lane.
  (location-coords> anchor2 40 20)
  (location-coords> mid2 40 12)
  (location-coords> dest2 40 4)
  (location-coords> near2 43 4)
  (location-coords> hidden2 37 4)
  (has-location mine2 anchor2)
  (anchored-at mine2 anchor2)
  (has-location box2 anchor2)
  (on box2 mine2)
  (has-position wall-blower2 anchor2)
  (aimed-at wall-blower2 dest2)
  (has-position plate2 dest2)
  (has-location box3 mid2)
  (has-location agent2 mid2)
  (on agent2 box3)
  (has-location box4 near2)
  (has-location agent3 near2)
  (on agent3 box4)
  (los-via near2 () dest2)
  (los-via anchor2 () mid2)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!))
)


;;;; CHARACTERIZATION ;;;;


(define-test-claim stationary-mine-ride-sight
  ;; An agent 3 m beside the path is in danger, and 6 m is out of range.  A wall between that
  ;; hides all of the path within range shelters it; one that hides only the nearest part
  ;; does not.
  (stationary-mine-leg-dangerous-p 3 12 '(0 20 0 4) 5 nil nil)
  (not (stationary-mine-leg-dangerous-p 6 12 '(0 20 0 4) 5 nil nil))
  (not (stationary-mine-leg-dangerous-p
         3 12 '(0 20 0 4) 5
         (stationary-mine-hidden-spans 3 12 nil '(0 20 0 4) nil '((3/2 9 3/2 15 0 4)))
         nil))
  (stationary-mine-leg-dangerous-p
    3 12 '(0 20 0 4) 5
    (stationary-mine-hidden-spans 3 12 nil '(0 20 0 4) nil '((3/2 11 3/2 13 0 4)))
    nil)
  ;; Jammed, it is in danger only on a stretch that every jammer loses sight of.
  (not (stationary-mine-leg-dangerous-p 3 12 '(0 20 0 4) 5 nil '(nil)))
  (stationary-mine-leg-dangerous-p 3 12 '(0 20 0 4) 5 nil '(((1/4 3/4))))
  (not (stationary-mine-leg-dangerous-p 3 12 '(0 20 0 4) 5 nil '(((1/4 3/4)) ((0 1/4))))))


(define-test-claim stationary-mine-waits-beside-occupied-plate
  ;; Carried to dest4 while agent4 holds plate4, the mine rests on the floor there.
  (member '(has-location mine4 dest4) (database *start-state*) :test #'equal)
  (not (member '(on mine4 plate4) (database *start-state*) :test #'equal))
  (member '(turning wall-blower4) (database *start-state*) :test #'equal))


(define-query stationary-mine-scenarios-valid ()
  (and
    ;; Ride lane: the mine rode to plate-site and holds plate1 down, keeping the blower on
    ;; after agent1 left plate3.  Jamming is not demanded here, so that only the ride check
    ;; rules out the unjammed 3-step plan.
    (has-location agent1 mid)
    (not (on agent1 plate3))
    (not (depressed plate3))
    (has-location mine1 plate-site)
    (on mine1 plate1)
    (depressed plate1)
    (turning wall-blower1)
    (or (not (jamming jammer1 mine1))  ;a jammer at start still sees the landed mine
        (not (lethal mine1)))

    ;; Vacated-plate lane: agent4 stepped off plate4 and the mine took its place.
    (has-location agent4 dest4)
    (not (on agent4 plate4))
    (has-location mine4 dest4)
    (on mine4 plate4)
    (depressed plate4)
    (turning wall-blower4)

    ;; Initialization lane: the ride carried box2 and spared the agents above its level.
    (has-location mine2 dest2)
    (on mine2 plate2)
    (depressed plate2)
    (has-location box2 dest2)
    (on box2 mine2)
    (lethal mine2)
    (has-location agent2 mid2)
    (has-location agent3 near2)
    (not (safe near2))
    (safe hidden2)
    (safe-for-agent agent3 near2)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation stationary-mine-ride-never-kills stationary-mine-ride-kills
  (?mine stationary-mine ?current location ?destination location ?chain)
  (do ?mine ?current ?destination ?chain nil)
  "Drops the ride check.  The unjammed plan for the ride lane -- move to mid, step onto
   plate3, step off -- then survives the mine passing mid, so the problem solves at the
   wrong length.")


(define-goal
  (stationary-mine-scenarios-valid))
