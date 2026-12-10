;;; Filename: problem-beam-rotation-test.lisp

;;; Beams that go dark in turn without end.  Three beams crossing in a triangle, each stopped
;;; by the next, are each always stopped at one crossing or the other, so nothing at their
;;; ends ever lights and the position is kept (D, seen in the game's intersect level, and
;;; told 2026-12-09).  A loop that switches a relay on and off is not modelled, and its state
;;; is still discarded.
;;;
;;; Triangle (intersect's own coordinates).  Connector1 at site1 sends blue north to
;;; receiver3; connector2 at site2 is paired with transmitter2, whose beam blue already cuts
;;; at (15,9.8), so it is dark.  The agent at site3 holds connector3 and must leave it there
;;; lit red, paired with transmitter2 and receiver4.  Its beam to receiver4 crosses
;;; transmitter2's beam to connector2 at (17.9,8) and blue at (15,8), closing the triangle.
;;; Transmitter2's beam to connector3 also crosses blue, at (15,11.6), but blue never gets
;;; that far, so connector3 is lit.
;;;
;;; Feedback (far to the east).  Transmitter4 lights connector4, which lights connector5.  A
;;; beam from connector5 to receiver5 would cut connector4's feed, putting out both, which
;;; would restore the feed.  The claim pairs them in a copy of the start state.
;;;
;;; Expected minimum path length: two -- select connector3's termini and put it down.

(in-package :ww)


(ww-set *problem-name* beam-rotation-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (site1 site2 site3 site4 site5)
  connector (connector1 connector2 connector3 connector4 connector5)
  transmitter (transmitter1 transmitter2 transmitter4)
  receiver (receiver2 receiver3 receiver4 receiver5)
  hue (blue red))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech beam-relay)
(include-tech beam-crossing)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Triangle.
  (location-coords> site1 15 5)
  (location-coords> site2 21 6)
  (location-coords> site3 24 8)
  (apparatus-coords> transmitter1 15 1/10)
  (apparatus-coords> transmitter2 7 149/10)
  (apparatus-coords> receiver2 229/10 5)
  (apparatus-coords> receiver3 15 199/10)
  (apparatus-coords> receiver4 1/10 8)
  (has-chroma transmitter1 blue)
  (has-chroma transmitter2 red)
  (has-chroma receiver2 red)
  (has-chroma receiver3 blue)
  (has-chroma receiver4 red)
  (los-via site1 () transmitter1)
  (los-via site1 () receiver3)
  (los-via site2 () transmitter2)
  (los-via site2 () receiver2)
  (los-via site3 () transmitter2)
  (los-via site3 () receiver4)
  (has-location connector1 site1)
  (paired connector1 transmitter1)
  (paired connector1 receiver3)
  (has-location connector2 site2)
  (paired connector2 transmitter2)
  (paired connector2 receiver2)
  (has-location agent1 site3)
  (holding agent1 connector3)

  ;; Feedback.
  (location-coords> site4 110 0)
  (location-coords> site5 110 10)
  (apparatus-coords> transmitter4 100 0)
  (apparatus-coords> receiver5 100 -10)
  (has-chroma transmitter4 red)
  (has-chroma receiver5 red)
  (los-via site4 () transmitter4)
  (los-via site4 () site5)
  (los-via site5 () receiver5)
  (has-location connector4 site4)
  (paired connector4 transmitter4)
  (paired connector4 connector5)
  (has-location connector5 site5))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim beam-feedback-discarded
  (let ((trial (copy-problem-state *start-state*)))
    (and (member '(color connector5 red) (database trial) :test #'equal)
         (progn (add-proposition '(paired connector5 receiver5) (problem-state.idb trial))
                (funcall 'propagate-changes! trial)
                (state-is-inconsistent trial)))))


(define-goal
  (and (has-location connector3 site3)
       (paired connector3 receiver4)
       (color connector3 red)
       (color connector1 blue)
       (not (color connector2 red))
       (not (active receiver2))
       (not (active receiver3))
       (not (active receiver4))
       (= (length (current-crossing-set)) 3)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation endless-crossings-unkept endless-beam-crossings ()
  (values nil nil)
  "Discards every position whose beams never settle.  The triangle can then not be formed.")
