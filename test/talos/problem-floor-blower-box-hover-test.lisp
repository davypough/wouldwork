;;; Filename: problem-floor-blower-box-hover-test.lisp

;;; A stream that holds a box higher than an agent (BOX-HOVER-ELEVATION>, measured in
;;; cloud-bouncer, 2026-12-22).  BLOWER1 at BASE1 holds an agent's feet at 4 and a box's base
;;; at 5, and what stands on the box is that much higher.
;;;
;;; Expected minimum path length: one -- AGENT1 steps onto BLOWER1 and rides up.


(in-package :ww)


(ww-set *problem-name* floor-blower-box-hover-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  box (box1)
  floor-blower (blower1 blower2)
  location (base1 loft1 base2 loft2))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech floor-blower)
(include-tech step)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position blower1 base1)
  (aimed-at blower1 loft1)
  (has-elevation loft1 4)
  (has-location agent1 base1)
  (has-position blower2 base2)
  (aimed-at blower2 loft2)
  (has-elevation loft2 4)
  (box-hover-elevation> loft2 5)
  (has-location box1 base2)
  (on box1 blower2)
  (has-location agent2 base2)
  (on agent2 box1))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim box-hovers-above-agent-level
  (and (= (base *start-state* 'box1) 5)
       (= (base *start-state* 'agent2) 6)
       (= (location-elevation *start-state* 'loft2) 4)))


(define-test-claim hover-elevation-names-a-stream
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((aimed-at blower1 loft1)
          (box-hover-elevation> base1 5))
        :checks '(floor-blowing-init-check)))
    'init-check-failure
    :containing "which no floor drive"
    :check 'floor-blowing-init-check))


;;;; GOAL ;;;;


(define-goal
  (and (has-location agent1 loft1)
       (= (base agent1) 4)
       (= (base box1) 5)))


;;;; MUTATIONS ;;;;


(define-query-mutation box-hovers-as-agent unsupported-base (?object ?location)
  (do ?object (fixed-base ?location))
  "A box hovers at the destination's own level, so BOX1's base is at 4.")
