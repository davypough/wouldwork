;;; Filename: problem-walk-under-stream-test.lisp

;;; Walking under a running wall stream.  Anything below a stream passes freely (told by D,
;;; 2026-12-10), and a stream strikes an agent standing at level L iff L < stream <= L + 3/2,
;;; the agent's height, as the sweep strikes a body (Differs 18).
;;;
;;; Two walks are written across uncontrolled, always running wall blowers.  HIGH-BLOWER's
;;; stream is 2 up and passes over AGENT1's head, so AGENT1 walks from NEAR-A to FAR-A.
;;; LOW-BLOWER's stream is at the default 1 and strikes AGENT2, who cannot walk from NEAR-B
;;; to FAR-B.
;;;
;;; Expected minimum path length: one -- AGENT1's walk.  When every running stream barred a
;;; walk, there was no solution.

(in-package :ww)


(ww-set *problem-name* walk-under-stream-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (near-a far-a swept-a end-a near-b far-b swept-b end-b)
  wall-blower (high-blower low-blower))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech wall-blower)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position high-blower swept-a)
  (aimed-at high-blower end-a)
  (has-elevation high-blower 2)
  (traverse-via near-a ((high-blower)) far-a)
  (has-location agent1 near-a)
  (has-position low-blower swept-b)
  (aimed-at low-blower end-b)
  (traverse-via near-b ((low-blower)) far-b)
  (has-location agent2 near-b))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim walk-under-stream-walks
  ;; Both streams run; only the low one bars its walk.
  (member '(blowing high-blower) (list-database (problem-state.idb *start-state*))
          :test #'equal)
  (member '(blowing low-blower) (list-database (problem-state.idb *start-state*))
          :test #'equal)
  (funcall 'one-step-walkable *start-state* 'agent1 'near-a 'far-a)
  (not (funcall 'one-step-walkable *start-state* 'agent2 'near-b 'far-b)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation walk-under-stream-always-struck stream-misses-walker
  (?agent agent ?obstacle ?level)
  (do ?agent ?obstacle ?level nil)
  "Lets every running stream bar a walk, whatever its height, as before the fix.  AGENT1 then
   cannot walk under HIGH-BLOWER's stream, failing the walks claim.")


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 far-a))
