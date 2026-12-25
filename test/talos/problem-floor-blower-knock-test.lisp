;;; Filename: problem-floor-blower-knock-test.lisp

;;; What a floor stream does with an occupant already hovering at its destination (told by
;;; D, 2026-12-14; -floor-blowing's BLOW-OCCUPANTS-AWAY!):
;;;   - an agent riding up knocks a hovering box down to the ground at the drive's location
;;;     and hovers in its place (escort-mission V5);
;;;   - a box launched under a hovering agent or box carries it on its top, both hovering.
;;;
;;; BLOWER1 at BASE1 holds BOX1 hovering at LOFT1; AGENT1 stands on the floor at BASE1.
;;; BOX2 starts on BLOWER2 at BASE2, under AGENT2 hovering at LOFT2; BOX3 starts on BLOWER3
;;; at BASE3, under BOX4 hovering at LOFT3.  The start state settles the last two cases.
;;;
;;; Expected minimum path length: one -- AGENT1 steps onto BLOWER1 and rides up.

(in-package :ww)


(ww-set *problem-name* floor-blower-knock-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (base1 loft1 base2 loft2 base3 loft3)
  box (box1 box2 box3 box4)
  floor-blower (blower1 blower2 blower3))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech floor-blower)
(include-tech step)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position blower1 base1)
  (aimed-at blower1 loft1)
  (has-elevation loft1 4)
  (has-location box1 loft1)
  (has-location agent1 base1)
  (has-position blower2 base2)
  (aimed-at blower2 loft2)
  (has-elevation loft2 4)
  (has-location box2 base2)
  (on box2 blower2)
  (has-location agent2 loft2)
  (has-position blower3 base3)
  (aimed-at blower3 loft3)
  (has-elevation loft3 4)
  (has-location box3 base3)
  (on box3 blower3)
  (has-location box4 loft3))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim launched-box-carries-hovering-occupant
  ;; BOX2 rose under AGENT2, and BOX3 under BOX4: each now carries it, all hovering.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(has-location box2 loft2) facts :test #'equal)
         (member '(on agent2 box2) facts :test #'equal)
         (member '(has-location box3 loft3) facts :test #'equal)
         (member '(on box4 box3) facts :test #'equal)
         (member '(has-location box4 loft3) facts :test #'equal)
         (member '(has-location box1 loft1) facts :test #'equal))))


;;;; GOAL ;;;;


(define-goal
  (and (has-location agent1 loft1)
       (has-location box1 base1)
       (not (exists (?s support)
              (on box1 ?s)))))


;;;; MUTATIONS ;;;;


(define-update-mutation hovering-box-not-knocked knock-hovering-boxes! (?drive ?destination ?agent)
  (do ?drive ?destination ?agent nil)
  "An agent riding up leaves the hovering box in place, so BOX1 never reaches BASE1.")
