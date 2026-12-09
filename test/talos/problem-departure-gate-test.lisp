;;; Filename: problem-departure-gate-test.lisp

;;; A gate held open only by the moving agent's own body.  A fixed beam passes over
;;; BEAM-SITE to RECEIVER1, whose inverted control keeps GATE1 open only while the beam is
;;; blocked there.  An agent standing at BEAM-SITE blocks the beam and opens GATE1, but the
;;; gate closes as soon as the agent leaves, so the agent cannot walk through it (D,
;;; 2026-12-09).  It must instead fetch BOX1, set it down at BEAM-SITE, and then go.
;;;
;;; Expected minimum path length: four -- pick up the box, walk to BEAM-SITE, put it down,
;;; and walk through GATE1.  If the departing body still held the gate, two walks would do.

(in-package :ww)


(ww-set *problem-name* departure-gate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 5)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (near-site beam-site far-site)
  gate (gate1)
  box (box1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech gate)
(include-tech beam-direct)
(include-tech box)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 near-site)
  (has-location box1 near-site)
  (has-chroma transmitter1 red)
  (has-chroma receiver1 red)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (beam-site) receiver1)
  (controls ((receiver1)) gate1 inverted)
  (traverse-via near-site () beam-site)
  (traverse-via beam-site ((gate1)) far-site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 far-site))


;;;; CHARACTERIZATION ;;;;


(define-test-claim gate-starts-closed
  (not (member '(open gate1) (list-database (problem-state.idb *start-state*))
               :test #'equal)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation departing-body-still-blocks beam-blocker-occludes-location
  (?location location ?beam-elevation)
  (exists (?blocker beam-blocker)
    (and (has-location ?blocker ?location)
         (beam-blocker-spans-elevation ?blocker ?beam-elevation)))
  "Keeps a departing agent's body in the beam.  Two walks then reach FAR-SITE, so the
   four-step expectation must fail.")
