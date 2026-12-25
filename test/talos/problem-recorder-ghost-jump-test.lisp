;;; Filename: problem-recorder-ghost-jump-test.lisp

;;; A ghost's jump in place is part of its recording (-jump-for-another), and the live agent on
;;; the ghost's tray picks a box up at its top (jump-pickup).  Everything is at SITE.  box1
;;; stands on pedestal2 at 21/5; the ghost's tray is 3/2 up, a jump adds 5/4 and the agent
;;; reaches 3/2 more, 17/4 in all.  The live agent boards the tray from pedestal1, 9/10 up.  The
;;; ghost climbing pedestal1 instead of jumping would give only 39/10.
;;;
;;; Expected minimum path length: eight -- start the recorder; the ghost takes tray1*; the live
;;; agent climbs pedestal1 and then the tray; the ghost jumps; the live agent takes box1; the
;;; ghost puts the tray down and stops the recorder.

(in-package :ww)


(ww-set *problem-name* recorder-ghost-jump-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 8)

(ww-set *recorder-prefix-pruning* t)

(setf *expected-min-length* 8)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent1*)
  box (box1 box1*)
  tray (tray1 tray1*)
  recorder (recorder1)
  pedestal (pedestal1 pedestal2)
  pressure-plate (plate1)
  location (site elsewhere))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech box)
(include-tech tray)
(include-tech pedestal)
(include-tech jump)
(include-tech jump-pickup)
(include-tech recorder)


(defparameter *jump-in-place-height* 5/4)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position plate1 elsewhere)
  (has-location agent1 site)
  (has-position recorder1 site)
  (has-location tray1 site)
  (has-position pedestal1 site)
  (has-position pedestal2 site)
  (has-height pedestal1 9/10)  ;not a box's height, so no landing is ambiguous
  (has-height pedestal2 21/5)
  (has-location box1 site)
  (on box1 pedestal2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim only-the-ghost-jumps-for-another
  ;; Before a recording nobody jumps.  In one, the ghost can once it holds the tray; the live
  ;; agent, holding tray1, cannot.
  (flet ((after (state action) (apply-action-to-state action state nil))
         (legal (state action) (nth-value 1 (apply-action-to-state action state nil))))
    (let* ((started (after *start-state* '(start-recorder agent1)))
           (ghost-holds (after started '(pickup-tray agent1* tray1* site site)))
           (live-holds (after started '(pickup-tray agent1 tray1 site site))))
      (and (legal ghost-holds '(jump-for-another agent1* site))
           (not (legal started '(jump-for-another agent1* site)))
           (not (legal live-holds '(jump-for-another agent1 site)))))))


;;;; GOAL ;;;;


(define-goal
  (and (holding agent1 box1)
       (recorder-cycle-closed)))


;;;; MUTATIONS ;;;;


(define-query-mutation no-lift pickup-lift (?agent)
  (do ?agent 0)
  "The ghost's jump gives no reach, so AGENT1 never takes BOX1.")
