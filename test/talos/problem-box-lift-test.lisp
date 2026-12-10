;;; Filename: problem-box-lift-test.lisp

;;; An agent can pick up a box with something on it, which drops to what the box was resting
;;; on (told by D, 2026-12-10).  At each site an agent lifts a box:
;;;
;;;   plate-site: connector1 drops from box1 onto plate1, keeping its pairing and keeping
;;;     gate1 open;
;;;   ground-site: box3 drops from box2 to the ground, with connector2 still on it;
;;;   stack-site: connector3 drops from box5 onto box4;
;;;   tray-site: connector4 drops from box6 onto the tray another agent holds.
;;;
;;; A box with an agent on it, or on something it carries, cannot be lifted.
;;;
;;; Expected minimum path length: one -- agent1 picks up box1.

(in-package :ww)


(ww-set *problem-name* box-lift-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 1)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3 agent4 holder agent5 rider1 agent6 rider2)
  box (box1 box2 box3 box4 box5 box6 box7 box8 box9 step-box)
  connector (connector1 connector2 connector3 connector4)
  tray (tray1)
  pressure-plate (plate1)
  gate (gate1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (blue)
  location (plate-site ground-site stack-site tray-site ridden-site stacked-site))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gate)
(include-tech box)
(include-tech tray)
(include-tech beam-relay)
(include-tech visibility)
(include-tech topo-lower-bound)


;;;; INITIALIZATION ;;;;


(define-init
  ;; On a plate.
  (has-location agent1 plate-site)
  (has-position plate1 plate-site)
  (controls ((plate1)) gate1 normal)
  (has-location box1 plate-site)
  (on box1 plate1)
  (has-location connector1 plate-site)
  (on connector1 box1)
  (has-chroma transmitter1 blue)
  (has-chroma receiver1 blue)
  (los-via plate-site () transmitter1)
  (paired connector1 transmitter1)

  ;; On the ground, with a stack of two on the box.
  (has-location agent2 ground-site)
  (has-location box2 ground-site)
  (has-location box3 ground-site)
  (on box3 box2)
  (has-location connector2 ground-site)
  (on connector2 box3)

  ;; On another box.
  (has-location agent3 stack-site)
  (has-location box4 stack-site)
  (has-location box5 stack-site)
  (on box5 box4)
  (has-location connector3 stack-site)
  (on connector3 box5)

  ;; On a held tray, which an agent must be raised to reach.
  (has-location holder tray-site)
  (holding holder tray1)
  (has-location tray1 tray-site)
  (has-location box6 tray-site)
  (on box6 tray1)
  (has-location connector4 tray-site)
  (on connector4 box6)
  (has-location step-box tray-site)
  (has-location agent4 tray-site)
  (on agent4 step-box)

  ;; Under an agent, directly and with a box between.
  (has-location agent5 ridden-site)
  (has-location box7 ridden-site)
  (has-location rider1 ridden-site)
  (on rider1 box7)
  (has-location agent6 stacked-site)
  (has-location box8 stacked-site)
  (has-location box9 stacked-site)
  (on box9 box8)
  (has-location rider2 stacked-site)
  (on rider2 box9))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper box-lift-facts (agent box site)
  "The facts after AGENT lifts BOX at SITE, or NIL if it cannot."
  (multiple-value-bind (next-state valid-p)
      (apply-action-to-state (list 'pickup-box agent box site site) *start-state* nil)
    (and valid-p
         (database next-state))))


(define-test-helper box-lift-rest (facts object)
  "What OBJECT rests on in FACTS, or NIL for the ground."
  (third (find-if (lambda (fact)
                    (and (eq (first fact) 'on)
                         (eq (second fact) object)))
                  facts)))


(define-test-claim load-drops-onto-plate
  (let ((facts (box-lift-facts 'agent1 'box1 'plate-site)))
    (and (subsetp '((has-location connector1 plate-site)
                    (on connector1 plate1)
                    (depressed plate1)
                    (open gate1)
                    (paired connector1 transmitter1)
                    (color connector1 blue))
                  facts
                  :test #'equal)
         (null (box-lift-rest facts 'box1)))))


(define-test-claim load-drops-to-ground-with-its-own-load
  (let ((facts (box-lift-facts 'agent2 'box2 'ground-site)))
    (and (member '(has-location box3 ground-site) facts :test #'equal)
         (null (box-lift-rest facts 'box3))
         (eq (box-lift-rest facts 'connector2) 'box3))))


(define-test-claim load-drops-onto-lower-support
  (let ((facts (box-lift-facts 'agent3 'box5 'stack-site)))
    (and (eq (box-lift-rest facts 'connector3) 'box4)
         (null (box-lift-rest facts 'box5))))
  (let ((facts (box-lift-facts 'agent4 'box6 'tray-site)))
    (and (eq (box-lift-rest facts 'connector4) 'tray1)
         (null (box-lift-rest facts 'box6)))))


(define-test-claim agent-holds-box-down
  (null (box-lift-facts 'agent5 'box7 'ridden-site))
  (null (box-lift-facts 'agent6 'box8 'stacked-site))
  (null (box-lift-facts 'rider1 'box7 'ridden-site)))


(define-test-claim lifted-box-predecessors
  ;; Backward search guesses something that has dropped back onto the box.
  (let ((after (copy-problem-state *start-state*))
        (variants nil))
    (add-proposition '(on connector1 plate1) (problem-state.idb after))
    (setf variants (funcall 'lifted-box-rider-variants after))
    (and (some (lambda (variant)
                 (eq (box-lift-rest (database variant) 'connector1) 'box1))
               variants)
         ;; An agent is never guessed.
         (notany (lambda (variant)
                   (eq (box-lift-rest (database variant) 'agent5) 'box7))
                 variants))))


(define-test-claim lower-bounds-allow-for-drop
  ;; Lifting box1 also puts connector1 on plate1, so the goal is one action away.
  (<= (funcall 'topo-relaxed-lm-cut-bound *start-state*) 1)
  (<= (funcall 'topo-finite-resource-bound *start-state*) 1))


;;;; GOAL ;;;;


(define-goal
  (and (holding agent1 box1)
       (on connector1 plate1)
       (open gate1)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-update-mutation lifted-box-drops-load-to-ground drop-box-load!
  (?box box ?support)
  (do ?support
      (doall (?rider support-occupant)
        (if (on ?rider ?box)
          (not (on ?rider ?box)))))
  "Drops every load to the ground.  Nothing then presses plate1, and this
   characterization fails.")


(define-action-precondition-mutation pickup-box-ignores-agent-on-it pickup-box
  (and (bind (has-location ?agent $a-location))
       (bind (has-location ?box $box-location))
       (pickup-clear ?agent $a-location ?box $box-location))
  "Lets a box be lifted from under an agent, and this characterization fails.")
