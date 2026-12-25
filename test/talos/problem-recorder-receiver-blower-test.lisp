;;; Filename: problem-recorder-receiver-blower-test.lisp

;;; A floor blower run by a receiver, in a recorder problem (cloud-bouncer's floor-blower1),
;;; and the two recorder layers in one stream.
;;;
;;; The beam from transmitter1 to receiver1 crosses BEAM-SITE and runs blower1, which holds
;;; box1 at LOFT.  Once recording starts, box1* hovers there too.  A live body at BEAM-SITE
;;; stops the stream for the live box alone; a ghost body there stops it for both.  An agent
;;; riding up knocks down the box of its own layer only.
;;;
;;; Expected minimum path length: two -- agent1 starts the recorder and walks to BEAM-SITE.


(in-package :ww)


(ww-set *problem-name* recorder-receiver-blower-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent1*)
  box (box1 box1*)
  recorder (recorder1)
  floor-blower (blower1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (blue)
  location (home beam-site blower-site loft))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech box)
(include-tech step)
(include-tech beam-direct)
(include-tech walkability)
(include-tech floor-blower)
(include-tech recorder)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 home)
  (has-location box1 loft)
  (has-position recorder1 home)
  (has-position blower1 blower-site)
  (aimed-at blower1 loft)
  (has-elevation loft 4)
  (has-chroma transmitter1 blue)
  (has-chroma receiver1 blue)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (beam-site) receiver1)
  (controls ((receiver1)) blower1 normal)
  (traverse-via home () beam-site)
  (traverse-via home () blower-site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper receiver-blower-after (state &rest actions)
  "STATE after ACTIONS, each of which must be legal."
  (dolist (action actions state)
    (multiple-value-bind (next-state valid-p diagnostic)
        (apply-action-to-state action state nil)
      (unless valid-p
        (error "Test action failed: ~S (~S)" action diagnostic))
      (setf state next-state))))


(define-test-helper receiver-blower-holds (state &rest facts)
  "Whether every one of FACTS is in STATE."
  (let ((database (database state)))
    (every (lambda (fact) (member fact database :test #'equal)) facts)))


(define-test-helper receiver-blower-started ()
  (receiver-blower-after *start-state* '(start-recorder agent1)))


(define-test-claim live-cut-stops-stream-for-live-box
  (receiver-blower-holds
    (receiver-blower-after (receiver-blower-started)
                           '(move agent1 ((walk home nil beam-site))))
    '(has-location box1 blower-site) '(on box1 blower1)
    '(has-location box1* loft) '(recording-turning blower1)))


(define-test-claim ghost-cut-stops-stream-for-both
  (receiver-blower-holds
    (receiver-blower-after (receiver-blower-started)
                           '(move agent1* ((walk home nil beam-site))))
    '(has-location box1 blower-site) '(has-location box1* blower-site)))


(define-test-claim live-rider-knocks-live-box-only
  (receiver-blower-holds
    (receiver-blower-after (receiver-blower-started)
                           '(move agent1 ((walk home nil blower-site)))
                           '(move agent1 ((step (blower-site ground) nil (blower-site blower1)))))
    '(has-location agent1 loft)
    '(has-location box1 blower-site) '(has-location box1* loft)))


(define-test-claim ghost-rider-knocks-ghost-box-only
  (receiver-blower-holds
    (receiver-blower-after (receiver-blower-started)
                           '(move agent1* ((walk home nil blower-site)))
                           '(move agent1* ((step (blower-site ground) nil (blower-site blower1)))))
    '(has-location agent1* loft)
    '(has-location box1 loft) '(has-location box1* blower-site)))


;;;; GOAL ;;;;


(define-goal
  (and (has-location box1 blower-site)
       (has-location box1* loft)))


;;;; MUTATIONS ;;;;


(define-query-mutation recording-side-ignores-receiver recording-controller-energized (?controller)
  (do ?controller nil)
  "The recording side never sees the receiver lit, so BOX1* falls as soon as recording starts.")
