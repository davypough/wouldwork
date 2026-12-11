;;; Filename: problem-mine-anchor-plate-test.lisp

;;; A mine beside a free plate at its own anchor.  A mine moves only when a stream blows it
;;; (told by D, objects, Mine), so at its anchor, where no stream holds it, it stays on the
;;; floor beside the plate (Differs 15).  Only a mine that a stream holds away from its
;;; anchor is pushed onto a plate there when the plate is vacated (stationary-mine-test).
;;;
;;; MINE1 starts at its anchor ANCHOR (0,10), jammed by JAMMER1 there, beside the free
;;; PLATE1, which alone opens GATE1 between ANCHOR and EXIT (0,14).  AGENT1 stands at ANCHOR
;;; holding BOX1.  The mine leaves PLATE1 up, so AGENT1 must first put BOX1 on it.
;;;
;;; Expected minimum path length: two -- put BOX1 on PLATE1, then walk through GATE1.  When
;;; the mine pressed PLATE1 at once, one walk would do.

(in-package :ww)


(ww-set *problem-name* mine-anchor-plate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (anchor exit)
  stationary-mine (mine1)
  pressure-plate (plate1)
  gate (gate1)
  jammer (jammer1)
  box (box1))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gate)
(include-tech box)
(include-tech jammer)
(include-tech walkability)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> anchor 0 10)
  (location-coords> exit 0 14)
  (has-location mine1 anchor)
  (anchored-at mine1 anchor)
  (has-location jammer1 anchor)
  (jamming jammer1 mine1)
  (has-position plate1 anchor)
  (controls ((plate1)) gate1 normal)
  (traverse-via anchor ((gate1)) exit)
  (los-via anchor () exit)
  (has-location agent1 anchor)
  (holding agent1 box1))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim mine-anchor-plate-stays-off
  ;; The mine rests on the floor at its anchor, jammed, and PLATE1 is up.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(has-location mine1 anchor) facts :test #'equal)
         (not (member '(on mine1 plate1) facts :test #'equal))
         (not (member '(depressed plate1) facts :test #'equal))
         (not (member '(open gate1) facts :test #'equal))
         (not (member '(lethal mine1) facts :test #'equal)))))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1 exit))
