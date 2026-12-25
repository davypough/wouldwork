;;; Filename: problem-edge-jump-test.lisp

;;; Jumps across an edge worked out from coordinates, with *DERIVE-EDGE-JUMPS* on (agreed with
;;; D, 2026-12-22).  Each pair of locations below stands apart from the rest, its x-low on the
;;; ground and its x-high on an upper floor, with the edge of the same name between them:
;;;
;;;   step    a rise of 1: walker jumps up unaided;
;;;   tall    a rise of 2, exactly 5/2 apart: climber jumps up from box1, but ground-agent
;;;           cannot from the ground; upper-agent can jump down;
;;;   gated   a closed gate stands on the edge, and another, no higher than the upper floor,
;;;           in front of it: only the first is in the clause;
;;;   oneway  the problem writes only the drop, which stays one way;
;;;   stairs  the problem writes a staircase, which is kept beside the jump;
;;;   far, walled, double, misfit, barred: no jump, being too far apart, parted by a wall as
;;;           well or by two edges, by an edge that does not span the two levels, or
;;;           disallowed;
;;;   level   an edge between two locations at one level: no jump.
;;;
;;; Expected minimum path length: two -- walker's jump and climber's.

(in-package :ww)


(ww-set *problem-name* edge-jump-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (walker climber ground-agent upper-agent)
  box (box1)
  gate (gate1 gate2)
  wall (wall1)
  staircase (staircase1)
  edge (step tall gated oneway stairs far walled double1 double2 misfit barred level)
  location (step-low step-high tall-low tall-high gated-low gated-high
            oneway-low oneway-high stairs-low stairs-high far-low far-high
            walled-low walled-high double-low double-high misfit-low misfit-high
            barred-low barred-high level-low level-high))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech walkability)
(include-tech stairs)
(include-tech jump)


(defparameter *derive-edge-jumps* t)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall ((0 0) (50 0) (50 20) (0 20) (0 0)))

  (location-coords> step-low 2 2)
  (location-coords> step-high 4 2 1)
  (edge-segment> step 3 1 3 3)
  (has-height step 1)
  (has-location walker step-low)

  (location-coords> tall-low 10 2)
  (location-coords> tall-high 25/2 2 2)
  (edge-segment> tall 11 1 11 3)
  (has-height tall 2)
  (has-location box1 tall-low)
  (has-location climber tall-low)
  (on climber box1)
  (has-location ground-agent tall-low)
  (has-location upper-agent tall-high)

  (location-coords> gated-low 18 2)
  (location-coords> gated-high 20 2 2)
  (edge-segment> gated 19 1 19 3)
  (has-height gated 2)
  (gate-segment> gate1 19 1 19 3 2)
  (gate-segment> gate2 185/10 1 185/10 3)
  (has-height gate2 2)

  (location-coords> oneway-low 26 2)
  (location-coords> oneway-high 28 2 1)
  (edge-segment> oneway 27 1 27 3)
  (has-height oneway 1)
  (traverse-via> oneway-high ((oneway)) oneway-low)

  (location-coords> stairs-low 34 2)
  (location-coords> stairs-high 36 2 1)
  (edge-segment> stairs 35 1 35 3)
  (has-height stairs 1)
  (traverse-via stairs-low ((staircase1)) stairs-high)

  (location-coords> far-low 2 10)
  (location-coords> far-high 46/10 10 1)
  (edge-segment> far 3 9 3 11)
  (has-height far 1)

  (location-coords> walled-low 10 10)
  (location-coords> walled-high 12 10 1)
  (edge-segment> walled 11 9 11 11)
  (has-height walled 1)
  (wall-segment> wall1 105/10 9 105/10 11)

  (location-coords> double-low 18 10)
  (location-coords> double-high 20 10 1)
  (edge-segment> double1 185/10 9 185/10 11)
  (has-height double1 1)
  (edge-segment> double2 195/10 9 195/10 11)
  (has-height double2 1)

  (location-coords> misfit-low 26 10)
  (location-coords> misfit-high 28 10 1)
  (edge-segment> misfit 27 9 27 11)
  (has-height misfit 2)

  (location-coords> barred-low 34 10)
  (location-coords> barred-high 36 10 1)
  (edge-segment> barred 35 9 35 11)
  (has-height barred 1)
  (edge-jump-disallowed> barred-high barred-low)

  (location-coords> level-low 42 10)
  (location-coords> level-high 44 10)
  (edge-segment> level 43 9 43 11)
  (has-height level 1))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper edge-jump-facts ()
  "Every traversal fact across a level difference, once, as (relation low high family); a
   directed fact keeps its own order."
  (remove-duplicates
    (loop for (relation source family destination) in (list-static-db)
          when (and (member relation '(traverse-via traverse-via>))
                    (/= (funcall 'location-elevation *start-state* source)
                        (funcall 'location-elevation *start-state* destination)))
            collect (if (and (eq relation 'traverse-via)
                             (search "-HIGH" (symbol-name source)))
                      (list relation destination source family)
                      (list relation source destination family)))
    :test #'equal))


(define-test-claim edge-jumps-derived
  (null (set-exclusive-or
          (edge-jump-facts)
          '((traverse-via step-low step-high ((step)))
            (traverse-via tall-low tall-high ((tall)))
            (traverse-via gated-low gated-high ((gate1 gated)))
            (traverse-via stairs-low stairs-high ((staircase1) (stairs)))
            (traverse-via> oneway-high oneway-low ((oneway))))
          :test #'equal)))


(define-test-claim edge-between-equal-levels-gives-no-jump
  (not (find-if (lambda (fact)
                  (and (eq (first fact) 'traverse-via)
                       (member 'level-low fact)
                       (member 'level-high fact)
                       (member '(level) (third fact) :test #'equal)))
                (list-static-db))))


(define-test-claim heights-decide-the-jump
  ;; Up 2 from the ground is too far; down 2 is free.
  (null (find 'tall-high (funcall 'traversal-segments *start-state* 'ground-agent 'tall-low)
              :key #'fourth))
  (equal (find 'tall-low (funcall 'traversal-segments *start-state* 'upper-agent 'tall-high)
               :key #'fourth)
         '(jump tall-high (tall) tall-low)))


(define-test-claim unused-disallowals-are-found
  ;; Nothing would be derived for a pair already too far apart; every other disallowal is used.
  (null (funcall 'edge-jump-unused-disallowals *start-state*
                 (funcall 'walkability-coordinates-location-coords *start-state*)
                 nil
                 (funcall 'edge-jump-edge-records *start-state*)
                 (funcall 'edge-jump-door-records *start-state*)))
  (equal (funcall 'edge-jump-unused-disallowals *start-state*
                  (funcall 'walkability-coordinates-location-coords *start-state*)
                  nil nil nil)
         '((barred-high barred-low))))


;;;; GOAL ;;;;


(define-goal
  (and (has-location walker step-high)
       (has-location climber tall-high)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation edge-jump-overrides-written-jump edge-jump-authored
  (?a location ?b location)
  (not t)
  "Ignores the jumps the problem writes.  The one-way drop then gains a way back up, and this
   characterization fails.")


(define-query-mutation edge-jump-ignores-disallowal edge-jump-withheld
  (?a location ?b location)
  (not t)
  "Derives a disallowed jump.  The barred pair then has one, and this characterization fails.")
