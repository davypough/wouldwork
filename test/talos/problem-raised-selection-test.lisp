;;; Filename: problem-raised-selection-test.lisp

;;; An agent selects whatever it sees from where it stands, so one on a box can select over
;;; a low wall (told by D, 2026-12-10).  It sees from its own top, 3/2 above what it stands
;;; on.  wall1, 2 high, stands between BEHIND and both transmitter1 and connector5; wall2,
;;; 1 high, between ASIDE and transmitter2.  Each agent holds a connector:
;;;
;;;   agent1, on the ground at BEHIND, must get onto box1 before it can select
;;;     transmitter1 and connector5;
;;;   agent2, already on box2 there, can select both, and agent3, on the ground, neither;
;;;   agent4, on the ground at ASIDE, can select transmitter2 over wall2.
;;;
;;; Expected minimum path length: two -- agent1 jumps onto box1, then selects both.

(in-package :ww)


(ww-set *problem-name* raised-selection-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3 agent4)
  location (behind aside beyond)
  wall (wall1 wall2)
  box (box1 box2)
  connector (connector1 connector2 connector3 connector4 connector5)
  transmitter (transmitter1 transmitter2)
  hue (blue))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech beam-relay)
(include-tech visibility)
(include-tech jump)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> behind 0 0)
  (location-coords> aside 0 10)
  (location-coords> beyond 10 -1)
  (wall-segment> wall1 1 -3 1 3)
  (has-height wall1 2)
  (wall-segment> wall2 1 7 1 13)
  (has-height wall2 1)
  (apparatus-coords> transmitter1 10 1)
  (apparatus-coords> transmitter2 10 10)
  (has-chroma transmitter1 blue)
  (has-chroma transmitter2 blue)
  (has-location connector5 beyond)

  (has-location agent1 behind)
  (has-location box1 behind)
  (holding agent1 connector1)

  (has-location agent2 behind)
  (has-location box2 behind)
  (on agent2 box2)
  (holding agent2 connector2)

  (has-location agent3 behind)
  (holding agent3 connector3)

  (has-location agent4 aside)
  (holding agent4 connector4))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim selection-over-wall-from-box
  (connectable-terminus *start-state* 'agent2 'behind 'connector2 'transmitter1)
  (connectable-terminus *start-state* 'agent2 'behind 'connector2 'connector5))


(define-test-claim no-selection-over-wall-from-ground
  (not (connectable-terminus *start-state* 'agent3 'behind 'connector3 'transmitter1))
  (not (connectable-terminus *start-state* 'agent3 'behind 'connector3 'connector5)))


(define-test-claim selection-over-lower-wall-from-ground
  (connectable-terminus *start-state* 'agent4 'aside 'connector4 'transmitter2))


;;;; GOAL ;;;;


(define-goal
  (and (on agent1 box1)
       (selected connector1 transmitter1)
       (selected connector1 connector5)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation selection-sees-from-the-floor connectable-terminus
  (?agent agent ?vantage location ?connector connector ?terminus terminus)
  (do ?agent
      (or (and (transmitter ?terminus)
               (potentially-visible
                 ?vantage (+ (location-elevation ?vantage) (object-height ?connector))
                 ?terminus (top ?terminus)))
          (and (connector ?terminus)
               (different ?terminus ?connector)
               (bind (has-location ?terminus $terminus-location))
               (potentially-visible
                 ?vantage (+ (location-elevation ?vantage) (object-height ?connector))
                 $terminus-location (top ?terminus)))))
  "Looks from a connector's height on the floor, whatever the agent stands on.  Then nothing
   can be selected over wall1, and this characterization fails.")


(define-query-mutation selection-sees-through-walls potentially-visible
  (?location location ?near-elevation ?object visibility-object ?far-elevation)
  (not nil)
  "Lets the agent see through every wall.  agent3 can then select transmitter1 from the
   ground, and this characterization fails.")
