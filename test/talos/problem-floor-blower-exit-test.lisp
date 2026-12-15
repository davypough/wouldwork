;;; Filename: problem-floor-blower-exit-test.lisp

;;; Leaving a floor-stream hover (told by D, 2026-12-14; -floor-blowing's
;;; FLOOR-STREAM-EXIT-TRANSITIONS): an agent hovering at a floor drive's destination can jump
;;; back down to the ground at the drive's location, whether holding something or not.  What
;;; it puts down there drops to the ground at the drive's location too, the action naming that
;;; location; the ground at the hover is never offered (told by D, 2026-12-14; -placement's
;;; STREAM-DROP-LOCATION seam, overridden by -floor-blowing).
;;;
;;; BLOWER1 at BASE1 holds BOX1 hovering at LOFT1; AGENT1 stands on the floor at BASE1.
;;; AGENT2 starts hovering at LOFT2 over BLOWER2 at BASE2, holding BOX2.
;;;
;;; Expected minimum path length: four -- AGENT1 steps onto BLOWER1 and rides up, knocking
;;; BOX1 down to BASE1, jumps back down, and picks BOX1 up; AGENT2 jumps down still holding
;;; BOX2.

(in-package :ww)


(ww-set *problem-name* floor-blower-exit-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (base1 loft1 base2 loft2)
  box (box1 box2)
  floor-blower (blower1 blower2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech floor-blower)
(include-tech step)
(include-tech box)
(include-tech jump)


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
  (has-location agent2 loft2)
  (holding agent2 box2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper exit-test-put (form)
  "The state after FORM from the start state, or NIL if FORM is not legal there."
  (multiple-value-bind (next-state valid-p)
      (apply-action-to-state form *start-state* nil)
    (and valid-p next-state)))


(define-test-claim hovering-put-down-drops-below
  ;; AGENT2, hovering at LOFT2, puts BOX2 on the ground at BASE2; nothing rests at LOFT2.
  (not (exit-test-put '(put-box agent2 box2 ground loft2)))
  (let ((facts (database (exit-test-put '(put-box agent2 box2 ground base2)))))
    (and (member '(has-location box2 base2) facts :test #'equal)
         (member '(has-location agent2 loft2) facts :test #'equal)
         (not (find-if (lambda (fact)
                         (and (eq (first fact) 'on) (eq (second fact) 'box2)))
                       facts)))))


;;;; GOAL ;;;;


(define-goal
  (and (holding agent1 box1)
       (has-location agent1 base1)
       (holding agent2 box2)
       (has-location agent2 base2)))


;;;; MUTATIONS ;;;;


(define-query-mutation hover-exit-missing floor-stream-exit-transitions
  (?agent agent ?source-configuration)
  nil
  "Offers no way down from a hover, so neither agent can reach the ground.")


(define-query-mutation hover-put-down-stays stream-drop-location
  (?location location)
  (do ?location nil)
  "Names no location below a hover: BOX2 can then be put on the ground at LOFT2 and not at
   BASE2, and this characterization fails.")
