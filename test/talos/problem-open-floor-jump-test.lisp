;;; Filename: problem-open-floor-jump-test.lisp

;;; An agent can jump straight to another top across open floor, wherever the landing is
;;; within reach, horizontally and vertically (told by D, 2026-12-10).  No jump is written
;;; here: each pair of locations below stands apart from the rest.
;;;
;;;   hop1, hop2: hopper jumps from box1 to box2, 2 units away, in one move;
;;;   high1, high2: climber jumps from box3, 2 high, to box4, 3 high.  Nothing else there
;;;     would let it back up, so it must not get down;
;;;   near1, near2: exactly 5/2 units apart, and near3 a little farther from near1.  From
;;;     the ground at near1, walker can jump onto box5, but not box11, which is 2 high;
;;;   wall1, edge1, window1 and stream1 (the side of a wall blower's stream) each part a
;;;     pair that would otherwise be near enough, and up1 is a level above up2;
;;;   gate1 (closed), gate2 (open) and screen1 each stand across a jump;
;;;   plate-agent stands on plate1, and must step off before it can jump.
;;;
;;; Expected minimum path length: two -- hopper's jump and climber's.

(in-package :ww)


(ww-set *problem-name* open-floor-jump-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (hopper climber walker shut-agent open-agent light-agent laden-agent plate-agent)
  box (box1 box2 box3 box4 box5 box6 box7 box8 box9 box10 box11 cargo-box)
  pressure-plate (plate1)
  gate (gate1 gate2)
  screen (screen1)
  wall (wall1 wall2)
  edge (edge1)
  open-window (window1)
  wall-blower (blower1)
  location (hop1 hop2 high1 high2 near1 near2 near3
            walled1 walled2 edged1 edged2 window-side1 window-side2
            stream-side1 stream-side2 blower-site blower-end up1 up2
            shut1 shut2 open1 open2 screened1 screened2 plate-site beside-plate))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech jump)
(include-tech plate)
(include-tech step)
(include-tech walkability)
(include-tech wall-blower)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall ((0 0) (40 0) (40 20) (0 20) (0 0)))

  ;; From box to box.
  (location-coords> hop1 2 2)
  (location-coords> hop2 4 2)
  (has-location hopper hop1)
  (has-location box1 hop1)
  (on hopper box1)
  (has-location box2 hop2)
  (location-coords> high1 10 2)
  (location-coords> high2 12 2)
  (has-location climber high1)
  (has-location box3 high1)
  (has-height box3 2)
  (on climber box3)
  (has-location box4 high2)
  (has-height box4 3)

  ;; From the ground, at the greatest distance and beyond it.
  (location-coords> near1 18 2)
  (location-coords> near2 39/2 4)
  (location-coords> near3 154/10 2)
  (has-location walker near1)
  (has-location box5 near2)
  (has-location box6 near3)
  (has-location box11 near2)
  (has-height box11 2)

  ;; Things a jump across open floor does not cross.
  (location-coords> walled1 2 8)
  (location-coords> walled2 4 8)
  (wall-segment> wall1 3 7 3 9)
  (location-coords> edged1 10 8)
  (location-coords> edged2 12 8)
  (edge-segment> edge1 11 7 11 9)
  (location-coords> window-side1 18 8)
  (location-coords> window-side2 20 8)
  (window-segment> window1 19 7 19 9)
  (location-coords> stream-side1 30 11)
  (location-coords> stream-side2 30 13)
  (wall-segment> wall2 25 10 25 14)
  (location-coords> blower-site 251/10 12)
  (location-coords> blower-end 34 12)
  (has-position blower1 blower-site)
  (aimed-at blower1 blower-end)
  (stream-width blower1 1)
  (location-coords> up1 36 2 1)
  (location-coords> up2 38 2)

  ;; Across a closed gate, an open gate and a screen.
  (location-coords> shut1 2 14)
  (location-coords> shut2 4 14)
  (gate-segment> gate1 3 13 3 15)
  (has-location shut-agent shut1)
  (has-location box7 shut2)
  (location-coords> open1 10 14)
  (location-coords> open2 12 14)
  (gate-segment> gate2 11 13 11 15)
  (open gate2)
  (has-location open-agent open1)
  (has-location box8 open2)
  (location-coords> screened1 18 14)
  (location-coords> screened2 20 14)
  (screen-segment> screen1 19 13 19 15)
  (has-location light-agent screened1)
  (has-location laden-agent screened1)
  (holding laden-agent cargo-box)
  (has-location box9 screened2)

  ;; From a plate.
  (location-coords> plate-site 26 2)
  (location-coords> beside-plate 28 2)
  (has-position plate1 plate-site)
  (has-location plate-agent plate-site)
  (on plate-agent plate1)
  (has-location box10 beside-plate))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper open-floor-jump-facts ()
  "Every JUMP-VIA fact as ((location location) barriers), once, its locations by name."
  (remove-duplicates
    (loop for (relation source barriers destination) in (list-static-db)
          when (eq relation 'jump-via)
            collect (list (sort (list source destination) #'string<) barriers))
    :test #'equal))


(define-test-helper open-floor-jumps-from (agent)
  "AGENT's jumps at the start, each as (barriers destination-configuration)."
  (loop for (mode nil barriers destination)
          in (funcall 'configuration-transition-results *start-state* agent)
        when (eq mode 'jump)
          collect (list barriers destination)))


(define-test-claim open-floor-pairs-within-reach
  ;; No wall, edge, window, stream or change of level parts any of these, and near3 is too
  ;; far from near1.
  (null (set-exclusive-or
          (open-floor-jump-facts)
          '(((hop1 hop2) nil)
            ((high1 high2) nil)
            ((near1 near2) nil)
            ((shut1 shut2) (gate1))
            ((open1 open2) (gate2))
            ((screened1 screened2) (screen1))
            ((beside-plate plate-site) nil))
          :test #'equal)))


(define-test-claim jump-from-top-to-top
  ;; Down to its own ground, or across; never straight to the ground across the way.
  (null (set-exclusive-or (open-floor-jumps-from 'hopper)
                          '((nil (hop1 ground)) (nil (hop2 box2)))
                          :test #'equal))
  (null (set-exclusive-or (open-floor-jumps-from 'climber)
                          '((nil (high1 ground)) (nil (high2 box4)))
                          :test #'equal)))


(define-test-claim jump-from-ground-to-top
  (equal (open-floor-jumps-from 'walker) '((nil (near2 box5)))))


(define-test-claim jump-needs-gates-and-screens-passable
  (null (open-floor-jumps-from 'shut-agent))
  (equal (open-floor-jumps-from 'open-agent) '(((gate2) (open2 box8))))
  (equal (open-floor-jumps-from 'light-agent) '(((screen1) (screened2 box9))))
  (null (open-floor-jumps-from 'laden-agent)))


(define-test-claim step-off-plate-before-jumping
  (equal (funcall 'configuration-transition-results *start-state* 'plate-agent)
         '((step (plate-site plate1) nil (plate-site ground)))))


;;;; GOAL ;;;;


(define-goal
  (and (on hopper box2)
       (has-location hopper hop2)
       (not (support-occupied box1))
       (on climber box4)
       (has-location climber high2)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation no-jump-across-open-floor jump-open-floor-transition
  (?agent agent ?source-configuration ?source location ?source-elevation
   ?destination-configuration ?destination location ?target-elevation)
  (not t)
  "Leaves only written jumps.  hopper cannot then jump to box2, and this characterization
   fails.")


(define-query-mutation open-floor-jump-ignores-height jump-elevation-reachable
  (?agent agent ?source-elevation ?target-elevation)
  (not nil)
  "Lets a jump rise any distance.  walker then reaches box11 from the ground, and this
   characterization fails.")


(define-query-mutation open-floor-jump-ignores-gates obstacle-clear
  (?agent agent ?obstacle (either gate screen))
  (not nil)
  "Lets a jump pass a closed gate.  shut-agent then reaches box7, and this
   characterization fails.")
