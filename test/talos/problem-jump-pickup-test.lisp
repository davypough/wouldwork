;;; Filename: problem-jump-pickup-test.lisp

;;; Picking cargo up at the top of the jump of whoever holds the tray one stands on
;;; (jump-pickup), and the height of a held tray (*HELD-TRAY-HEIGHT*).
;;;
;;; With cloud-bouncer's measures, a tray AGENT2 holds is 2.05 up, a jump raises 1.25, and
;;; AGENT1 reaches 1.5 more: 4.8 in all.  At SITE, box1 stands on pedestal1 at 4.7, within
;;; that; box2 on pedestal2 at 4.9 is not.  Neither is in reach without the jump.  tray2,
;;; jammer1 and axe1, beside box1, show that the reach is not the box's alone.
;;;
;;; Expected minimum path length: two -- AGENT2 jumps, and AGENT1 picks up box1.


(in-package :ww)


(ww-set *problem-name* jump-pickup-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3)
  box (box1 box2)
  tray (tray1 tray2)
  jammer (jammer1)
  axe (axe1)
  pedestal (pedestal1 pedestal2)
  pressure-plate (plate1)  ;gives propagation something to derive
  location (site elsewhere))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech box)
(include-tech tray)
(include-tech pedestal)
(include-tech jammer)
(include-tech axe)
(include-tech jump-pickup)


(defparameter *held-tray-height* 41/20)


(defparameter *jump-in-place-height* 5/4)


;;;; INITIALIZATION ;;;;


(define-init
  (has-position plate1 elsewhere)
  (has-position pedestal1 site)
  (has-height pedestal1 47/10)
  (has-position pedestal2 site)
  (has-height pedestal2 49/10)
  (has-location box1 site)
  (on box1 pedestal1)
  (has-location box2 site)
  (on box2 pedestal2)
  (has-location tray2 site)
  (on tray2 pedestal1)
  (has-location jammer1 site)
  (on jammer1 pedestal1)
  (has-location axe1 site)
  (on axe1 pedestal1)
  (has-location agent2 site)
  (has-location tray1 site)
  (holding agent2 tray1)
  (has-location agent1 site)
  (on agent1 tray1)
  (has-location agent3 site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper jump-pickup-legal-p (state action)
  (nth-value 1 (apply-action-to-state action state nil)))


(define-test-helper jump-pickup-after-jump ()
  (apply-action-to-state '(jump-for-another agent2 site) *start-state* nil))


(define-test-claim held-tray-height-includes-thickness
  (and (= (top *start-state* 'tray1) 41/20)
       (= (base *start-state* 'tray1) 39/20)
       (= (base *start-state* 'agent1) 41/20)))


(define-test-claim only-the-carrier-s-jump-reaches
  ;; AGENT1 on the tray reaches box1 during the jump and not before, and never box2.  AGENT3
  ;; on the ground, whom nobody carries, reaches neither, and has no cause to jump.
  (let ((jumped (jump-pickup-after-jump)))
    (and (jump-pickup-legal-p jumped '(pickup-box agent1 box1 site site))
         (not (jump-pickup-legal-p *start-state* '(pickup-box agent1 box1 site site)))
         (not (jump-pickup-legal-p jumped '(pickup-box agent1 box2 site site)))
         (not (jump-pickup-legal-p jumped '(pickup-box agent3 box1 site site)))
         (not (jump-pickup-legal-p *start-state* '(jump-for-another agent3 site))))))


(define-test-claim any-cargo-is-in-reach
  (let ((jumped (jump-pickup-after-jump)))
    (every (lambda (action)
             (and (jump-pickup-legal-p jumped action)
                  (not (jump-pickup-legal-p *start-state* action))))
           '((pickup-tray agent1 tray2 site site)
             (pickup-jammer agent1 jammer1 site)
             (pickup-axe agent1 axe1 site site)))))


(define-test-claim jumper-lands-at-the-next-action
  (let* ((jumped (jump-pickup-after-jump))
         (picked (apply-action-to-state '(pickup-box agent1 box1 site site) jumped nil)))
    (and (member '(jumping agent2) (database jumped) :test #'equal)
         (not (member '(jumping agent2) (database picked) :test #'equal)))))


;;;; GOAL ;;;;


(define-goal
  (and (holding agent1 box1)
       (on agent1 tray1)))


;;;; MUTATIONS ;;;;


(define-query-mutation nobody-can-jump jump-for-another-ready (?agent ?location)
  (do ?agent ?location nil)
  "AGENT2 cannot jump, so AGENT1 never reaches BOX1.")
