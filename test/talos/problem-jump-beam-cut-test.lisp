;;; Filename: problem-jump-beam-cut-test.lisp

;;; Passing a gate while another agent's jump cuts a beam for a moment (jump-beam-cut).
;;;
;;; The beam from transmitter1 to receiver1 crosses JUMP-SITE at 2, above AGENT2 standing
;;; there (3/2) and within its jump of 1/2.  Gate1 is open only while receiver1 is dark.
;;; AGENT1 waits at NEAR, one walk from FAR through gate1.  AGENT3, at REMOTE, would first
;;; have to walk to NEAR, so it is not offered the passage.
;;;
;;; Expected minimum path length: two -- AGENT2 jumps, and AGENT1 goes through gate1.


(in-package :ww)


(ww-set *problem-name* jump-beam-cut-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3)
  gate (gate1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (red)
  location (near far remote jump-site))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech gate)
(include-tech beam-direct)
(include-tech walkability)
(include-tech jump-beam-cut)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 near)
  (has-location agent2 jump-site)
  (has-location agent3 remote)
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (has-elevation transmitter1 2)
  (has-elevation receiver1 2)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (jump-site) receiver1)
  (controls ((receiver1)) gate1 inverted)
  (traverse-via near ((gate1)) far)
  (traverse-via remote () near))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper jump-beam-cut-result (action)
  "The state after AGENT2's jump and then ACTION, or NIL if either is not legal."
  (multiple-value-bind (jumped jumped-p)
      (apply-action-to-state '(jump-for-another agent2 jump-site) *start-state* nil)
    (when jumped-p
      (multiple-value-bind (state valid-p) (apply-action-to-state action jumped nil)
        (and valid-p state)))))


(define-test-claim gate-closes-behind-the-passage
  (let* ((state (jump-beam-cut-result '(pass-gate-during-jump agent1 gate1 far)))
         (facts (and state (database state))))
    (and (member '(has-location agent1 far) facts :test #'equal)
         (member '(active receiver1) facts :test #'equal)
         (not (member '(open gate1) facts :test #'equal)))))


(define-test-claim only-a-waiting-agent-passes
  (and (not (jump-beam-cut-result '(pass-gate-during-jump agent3 gate1 far)))
       (not (jump-beam-cut-result '(move agent1 ((walk near (gate1) far)))))
       (not (jump-beam-cut-result '(pass-gate-during-jump agent2 gate1 far)))
       (not (nth-value 1 (apply-action-to-state
                           '(pass-gate-during-jump agent1 gate1 far) *start-state* nil)))))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 far))


;;;; MUTATIONS ;;;;


(define-query-mutation nobody-can-jump jump-for-another-ready (?agent ?location)
  (do ?agent ?location nil)
  "AGENT2 cannot jump, so the beam is never cut and GATE1 stays closed.")
