;;; Filename: problem-stationary-mine-ghost-test.lisp

;;; Stationary mine versus a recorder ghost (stationary-mine.lisp, rule 5).  One real mine1
;;; at anchor (0,0) serves both recorder layers; it has no recording copy, which the
;;; recorder's location check must accept.  gate1 stands between the mine and shielded
;;; (0,3).  It is inverted on weight-plate, which the mapped live-weight presses: closed in
;;; playback, but open in the recording view, where live-weight is absent.
;;;
;;;   * The ghost takes cover at shielded, 3 m from the mine.  The mine sees through gates
;;;     in playback state, so the closed gate shields the ghost even though its own
;;;     recording view has the gate open.
;;;   * The ghost steps into sight at exposed (3,0), with a clear line 3 m from the mine.
;;;     The mine kills it as it would the live agent, so that state is inconsistent and
;;;     pruned, though it would reach the goal in one step.
;;;
;;; Expected minimum path length: 2 (take cover, then leave).  1 means a killed ghost was not
;;; pruned; no solution means the mine read the ghost's recording view of gate1.

(in-package :ww)


(ww-set *problem-name* stationary-mine-ghost-test)
(ww-set *problem-type* planning)
(ww-set *solution-type* min-length)
(ww-set *tree-or-graph* graph)
(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


(define-types
  agent (live-agent ghost-agent live-weight ghost-weight)
  recorder (recorder1)
  pressure-plate (weight-plate)
  gate (gate1)
  stationary-mine (mine1)
  location (start anchor shielded exposed far-site spare-site)
  test-phase (phase0 phase1 done))


;; This characterizes the mine's ghost rule without installing the public recorder policy.
(include-tech -recorder-gate-shadow)
(include-tech -recorder-init-checks)
(include-tech plate)
(include-tech gate)
(include-tech visibility)
(include-tech stationary-mine)


(define-dynamic-relations
  (current-phase test-phase))


(define-init
  (recording-copy> live-agent ghost-agent)
  (recording-copy> live-weight ghost-weight)
  (location-coords> start 20 0)
  (location-coords> anchor 0 0)
  (location-coords> shielded 0 3)
  (location-coords> exposed 3 0)
  (location-coords> far-site 40 0)
  (location-coords> spare-site 40 10)
  (has-location live-agent start)
  (has-location ghost-agent start)
  (has-location live-weight far-site)
  (has-location ghost-weight spare-site)
  (has-position recorder1 start)
  (has-position weight-plate far-site)
  (on live-weight weight-plate)
  (controls ((weight-plate)) gate1 inverted)
  (has-location mine1 anchor)
  (anchored-at mine1 anchor)
  (los-via shielded (gate1) anchor)
  (los-via exposed () anchor)
  (current-phase phase0))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


(define-action ghost-steps-into-sight
  1
  ()
  (current-phase phase0)
  ("> ghost steps into the mine's clear sight")
  (assert (has-location ghost-agent exposed)
          (not (current-phase phase0))
          (current-phase done)
          (finally (propagate-changes!))))


(define-action ghost-takes-cover
  1
  ()
  (and (current-phase phase0)
       (not (open gate1))
       (recording-open gate1))
  ("> ghost takes cover behind the gate closed in playback")
  (assert (has-location ghost-agent shielded)
          (not (current-phase phase0))
          (current-phase phase1)
          (finally (propagate-changes!))))


(define-action ghost-leaves
  1
  ()
  (current-phase phase1)
  ("> ghost leaves cover")
  (assert (has-location ghost-agent start)
          (not (current-phase phase1))
          (current-phase done)
          (finally (propagate-changes!))))


(define-goal
  (and (current-phase done)
       (lethal mine1)
       (not (open gate1))
       (recording-open gate1)))
