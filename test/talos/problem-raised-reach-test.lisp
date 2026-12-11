;;; Filename: problem-raised-reach-test.lisp

;;; An agent on a box reaches over a wall no higher than the box, both to take and to set
;;; down (told by D, 2026-12-10).  Each pair of locations is 2 units apart, with something
;;; between:
;;;
;;;   near1, far1: wall1, 1 high.  agent1 gets onto box1 and picks up connector1 from far1;
;;;     agent2, already on box2, sets connector2 down there.  agent3, on the ground, reaches
;;;     nothing;
;;;   near2, far2: wall2, 3/2 high.  agent4, on a box 1 high, cannot reach over it, and
;;;     agent5, on a box 2 high, can;
;;;   near3, far3 and near4, far4: a wall 1 high with a gate standing on it, gate1 closed
;;;     and gate2 open.  agent6 and agent7 are each on a box 1 high;
;;;   near5, far5: a grated window, which nobody reaches over.
;;;
;;; Expected minimum path length: three -- agent1's jump and pickup, and agent2's put.

(in-package :ww)


(ww-set *problem-name* raised-reach-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3 agent4 agent5 agent6 agent7)
  location (near1 far1 near2 far2 near3 far3 near4 far4 near5 far5)
  wall (wall1 wall2 wall3 wall4)
  gate (gate1 gate2)
  grated-window (window1)
  box (box1 box2 box4 box5 box6 box7)
  connector (connector1 connector2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech beam-relay)
(include-tech jump)
(include-tech reachability)
(include-tech topo-lower-bound)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> near1 2 2)
  (location-coords> far1 4 2)
  (wall-segment> wall1 3 1 3 3)
  (has-height wall1 1)
  (has-location agent1 near1)
  (has-location box1 near1)
  (has-location connector1 far1)
  (has-location agent2 near1)
  (has-location box2 near1)
  (on agent2 box2)
  (holding agent2 connector2)
  (has-location agent3 near1)

  (location-coords> near2 12 2)
  (location-coords> far2 14 2)
  (wall-segment> wall2 13 1 13 3)
  (has-height wall2 3/2)
  (has-location agent4 near2)
  (has-location box4 near2)
  (on agent4 box4)
  (has-location agent5 near2)
  (has-location box5 near2)
  (has-height box5 2)
  (on agent5 box5)

  (location-coords> near3 2 12)
  (location-coords> far3 4 12)
  (wall-segment> wall3 3 11 3 13)
  (has-height wall3 1)
  (gate-segment> gate1 3 11 3 13 1)
  (has-location agent6 near3)
  (has-location box6 near3)
  (on agent6 box6)

  (location-coords> near4 12 12)
  (location-coords> far4 14 12)
  (wall-segment> wall4 13 11 13 13)
  (has-height wall4 1)
  (gate-segment> gate2 13 11 13 13 1)
  (open gate2)
  (has-location agent7 near4)
  (has-location box7 near4)
  (on agent7 box7)

  (location-coords> near5 22 2)
  (location-coords> far5 24 2)
  (window-segment> window1 23 1 23 3))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim reach-over-wall-no-higher-than-box
  (reachable *start-state* 'agent2 'far1 'near1)
  (not (reachable *start-state* 'agent1 'far1 'near1))
  (not (reachable *start-state* 'agent3 'far1 'near1))
  (not (reachable *start-state* nil 'far1 'near1)))


(define-test-claim no-reach-over-higher-wall
  (not (reachable *start-state* 'agent4 'far2 'near2))
  (reachable *start-state* 'agent5 'far2 'near2))


(define-test-claim gate-on-wall-must-be-open
  (not (reachable *start-state* 'agent6 'far3 'near3))
  (reachable *start-state* 'agent7 'far4 'near4))


(define-test-claim no-reach-over-grated-window
  (null (find-if (lambda (fact)
                   (and (member (first fact) '(reach-via reach-over))
                        (member 'near5 fact)))
                 (list-static-db))))


(define-test-claim lower-bound-allows-reach-over-wall
  ;; Setting connector2 down at far1 takes agent2 one action, with no move.
  (<= (topo-resource-bound-analysis.total
        (analyze-topo-finite-resource-bound *start-state* '(has-location connector2 far1)))
      1))


;;;; GOAL ;;;;


(define-goal
  (and (holding agent1 connector1)
       (has-location agent1 near1)
       (has-location agent2 near1)
       (has-location connector2 far1)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation wall-always-stops-reach reachable
  (?view ?target reach-target ?reacher location)
  (do ?view
      (or (eql ?target ?reacher)
          (and (bind (reach-via ?target $barriers ?reacher))
               (ww-loop for $b in $barriers
                        always (reachable-clear ?view $b)))))
  "Leaves out reach over a wall.  Nobody then reaches far1, and this characterization
   fails.")


(define-query-mutation reach-over-ignores-height reachable
  (?view ?target reach-target ?reacher location)
  (or (eql ?target ?reacher)
      (and (bind (reach-over ?target $height $barriers ?reacher))
           (ww-loop for $b in $barriers
                    always (reachable-clear ?view $b))))
  "Lets an agent on the ground reach over a wall, and this characterization fails.")
