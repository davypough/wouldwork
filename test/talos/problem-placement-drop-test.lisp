;;; Filename: problem-placement-drop-test.lisp

;;; An agent standing on a box, a pressure plate or a tray another agent holds may set the
;;; object it carries down there, and drops to the ground (told by D, 2026-12-09).  On a
;;; pedestal it stays: the top holds any number of occupants (told by D, 2026-12-12).  Four
;;; isolated lanes:
;;;
;;;   1. box-agent, on box1, jams wall-gears1 over a wall 7/5 high.  The line must leave the
;;;      jammer's top at 2, on the box: from the ground, at 1, the wall hides the gears.
;;;   2. tray-agent, on tray1 in holder's hands, puts connector1 on the tray, which holder
;;;      keeps.
;;;   3. pedestal-agent, on pedestal1, puts box2 on it and stays there beside box2.
;;;   4. plate-agent, on plate1, puts box3 on it, so the plate stays pressed.  It could also
;;;      put box3 on the ground and stay on the plate.
;;;
;;; Expected minimum path length: four, one action in each lane.

(in-package :ww)


(ww-set *problem-name* placement-drop-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (box-agent tray-agent holder pedestal-agent plate-agent)
  location (box-site gears-site tray-site pedestal-site plate-site)
  box (box1 box2 box3)
  tray (tray1)
  pedestal (pedestal1)
  pressure-plate (plate1)
  jammer (jammer1)
  connector (connector1)
  wall-gears (wall-gears1)
  wall (wall1))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech box)
(include-tech tray)
(include-tech pedestal)
(include-tech plate)
(include-tech jammer)
(include-tech beam-relay)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Box lane.
  (location-coords> box-site 0 0)
  (location-coords> gears-site 10 0)
  (wall-segment> wall1 5 -3 5 3)
  (has-height wall1 7/5)
  (has-position wall-gears1 gears-site)
  (has-location box1 box-site)
  (has-location box-agent box-site)
  (on box-agent box1)
  (holding box-agent jammer1)

  ;; Tray lane.
  (location-coords> tray-site 0 40)
  (has-location holder tray-site)
  (has-location tray1 tray-site)
  (holding holder tray1)
  (has-location tray-agent tray-site)
  (on tray-agent tray1)
  (holding tray-agent connector1)

  ;; Pedestal lane.
  (location-coords> pedestal-site 0 60)
  (has-position pedestal1 pedestal-site)
  (has-location pedestal-agent pedestal-site)
  (on pedestal-agent pedestal1)
  (holding pedestal-agent box2)

  ;; Plate lane.
  (location-coords> plate-site 0 80)
  (has-position plate1 plate-site)
  (has-location plate-agent plate-site)
  (on plate-agent plate1)
  (holding plate-agent box3))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim dropped-agent-predecessors
  ;; Backward search guesses a dropped agent back on the top it gave up.  Once off box1,
  ;; box-agent is the only one with a guess: every other agent stands on a support, except
  ;; HOLDER, which cannot stand on the tray it holds itself.
  (let ((state (copy-problem-state *start-state*)))
    (delete-proposition '(on box-agent box1) (problem-state.idb state))
    (let ((variants (funcall 'dropped-agent-variants state)))
      (and (= (length variants) 1)
           (member '(on box-agent box1) (database (first variants)) :test #'equal)))))


(define-test-claim plate-placement-choices
  ;; The plate the agent stands on and the ground are both offered.
  (null (set-exclusive-or
          '(plate1 ground)
          (funcall 'placement-options *start-state* 'plate-agent 'plate-site 'box3))))


(define-query placement-drop-scenarios-valid ()
  (and
    ;; Box lane.
    (turning-stopped-over-wall)
    (on jammer1 box1)
    (not (exists (?support support)
           (on box-agent ?support)))
    (has-location box-agent box-site)

    ;; Tray lane.
    (on connector1 tray1)
    (holding holder tray1)
    (not (exists (?support support)
           (on tray-agent ?support)))

    ;; Pedestal lane.
    (on box2 pedestal1)
    (on pedestal-agent pedestal1)

    ;; Plate lane.
    (on box3 plate1)
    (depressed plate1)
    (not (exists (?support support)
           (on plate-agent ?support)))))


(define-query turning-stopped-over-wall ()
  (and (jamming jammer1 wall-gears1)
       (not (turning wall-gears1))
       (not (jammer-target-visible-at nil box-site 1 wall-gears1))))


(define-goal
  (placement-drop-scenarios-valid))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation standing-agent-blocks-placement placement-top-clear
  (?agent agent ?surface support ?object cargo)
  (do ?agent
      (cleartop ?surface ?object))
  "Never discounts the agent on the top.  No lane's placement is then offered.")
