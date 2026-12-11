;;; Filename: problem-tray-gate-stop-test.lisp

;;; A gate closed in playback stops the real objects on the tray a ghost carries through it,
;;; and lets only the ghost objects pass (told by D, 2026-12-10).  Three ghosts each carry a
;;; tray from START past FRONT.  weight1 presses plate1 in playback but was not there during
;;; the recording, so gate1 is closed to real objects and open to ghosts.  Nothing presses
;;; plate2, so gate2 is open to both:
;;;
;;;   holder1* carries agent1 to FAR through gate1: agent1 is left on the ground at FRONT;
;;;   holder2* carries box1, with connector1 on it, the same way: both are left there, the
;;;     connector still on the box;
;;;   holder3* carries agent3 to SIDE through gate2: agent3 rides through.
;;;
;;; Expected minimum path length: three, one move for each ghost.

(in-package :ww)


(ww-set *problem-name* tray-gate-stop-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 3)


;;;; TYPES ;;;;


(define-types
  agent (holder1 holder1* holder2 holder2* holder3 holder3* agent1 agent1* agent3 agent3*)
  tray (tray1 tray1* tray2 tray2* tray3 tray3*)
  box (box1 box1* weight1 weight1*)
  connector (connector1 connector1*)
  recorder (recorder1)
  pressure-plate (plate1 plate2)
  gate (gate1 gate2)
  location (start front far side depot))


;;;; TECHNOLOGY INCLUDES ;;;;


;; This characterizes the tray's riders without installing the public recorder policy.
(include-tech -recorder-gate-shadow)
(include-tech -recorder-init-checks)
(include-tech plate)
(include-tech gate)
(include-tech tray)
(include-tech box)
(include-tech beam-relay)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (recording-in-progress)
  (has-position recorder1 depot)

  (has-location holder1* start)
  (holding holder1* tray1*)
  (has-location tray1* start)
  (has-location holder2* start)
  (holding holder2* tray2*)
  (has-location tray2* start)
  (has-location holder3* start)
  (holding holder3* tray3*)
  (has-location tray3* start)

  (has-location agent1 start)
  (has-location agent3 start)
  (has-location box1 start)
  (has-location connector1 start)
  (on connector1 box1)

  (has-location holder1 depot)
  (has-location holder2 depot)
  (has-location holder3 depot)
  (has-location tray1 depot)
  (has-location tray2 depot)
  (has-location tray3 depot)

  (has-position plate1 depot)
  (has-location weight1 depot)
  (on weight1 plate1)
  (controls ((plate1)) gate1 inverted)
  (has-position plate2 depot)
  (controls ((plate2)) gate2 inverted)

  (traverse-via start () front)
  (traverse-via front ((gate1)) far)
  (traverse-via start ((gate2)) side))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  ;; A real object may rest on a ghost's tray only during playback, so it is put there after
  ;; the initial placement checks.
  (assert (on agent1 tray1*)
          (on box1 tray2*)
          (on agent3 tray3*)
          (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim gate-stopped-rider-predecessors
  ;; Backward search guesses a real rider a gate may have stopped back on each ghost's tray.
  ;; A ghost, or anything on a real agent's tray, is never guessed.
  (let* ((after (apply-action-to-state
                  '(move holder1* ((walk start nil front) (walk front (gate1) far)))
                  *start-state* nil))
         (guessed (remove-duplicates
                    (loop for variant in (funcall 'gate-stopped-rider-variants after)
                          append (set-difference (database variant) (database after)
                                                 :test #'equal))
                    :test #'equal)))
    (and (member '(on agent1 tray1*) guessed :test #'equal)
         (member '(on weight1 tray2*) guessed :test #'equal)
         (notany (lambda (fact)
                   (member (third fact) '(tray1 tray2 tray3)))
                 guessed)
         (notany (lambda (fact)
                   (member (second fact) '(box1* agent1*)))
                 guessed))))


;;;; GOAL ;;;;


(define-query tray-gate-stop-scenarios-valid ()
  (and
    (has-location holder1* far)
    (has-location tray1* far)
    (has-location agent1 front)
    (not (exists (?support support)
           (on agent1 ?support)))
    (has-location holder2* far)
    (has-location tray2* far)
    (has-location box1 front)
    (not (exists (?support support)
           (on box1 ?support)))
    (has-location connector1 front)
    (on connector1 box1)
    (has-location holder3* side)
    (has-location agent3 side)
    (on agent3 tray3*)))


(define-goal
  (tray-gate-stop-scenarios-valid))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation gate-stops-no-rider gate-stopped-riders
  (?agent agent ?segment)
  (do ?agent ?segment nil)
  "Lets a ghost's tray carry real objects through any gate.  agent1 and box1 then reach FAR,
   and this characterization fails.")


(define-query-mutation gate-stops-every-rider gate-stopped-riders
  (?agent agent ?segment)
  (do (assign $riders nil)
      (if (ww-loop for $item in (third ?segment)
                   thereis (gate $item))
        (ww-loop for $object in (support-group ?agent)
          do (if (and (not (eql $object ?agent))
                      (bind (on $object $support))
                      (tray $support))
               (push $object $riders))))
      $riders)
  "Stops a rider at an open gate too.  agent3 is then left at START, and this
   characterization fails.")
