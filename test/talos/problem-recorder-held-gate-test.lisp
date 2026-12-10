;;; Filename: problem-recorder-held-gate-test.lisp

;;; The recorder copies the whole scene as it is when recording starts, including a gate
;;; that holds itself open.  Either plate1 or receiver1 opens gate1, and the beam from
;;; transmitter1 to receiver1 runs through gate1.  agent1 starts on plate1, so gate1 is open
;;; and the beam lights receiver1; when the agent steps off, the beam alone holds gate1 open.
;;; The agent cannot return to plate1 from HOME, where the recorder is.  So the ghost can
;;; pass gate1 only if it too has gate1 open from the start.  A body at BEAM-SITE cuts the
;;; beam.
;;;
;;; Expected minimum path length: four -- agent1 steps off plate1, walks to HOME and starts
;;; the recorder, and the ghost walks through gate1 to FAR.

(in-package :ww)


(ww-set *problem-name* recorder-held-gate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(ww-set *max-recorder-cycles* 2)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent1*)
  recorder (recorder1)
  pressure-plate (plate1)
  gate (gate1)
  transmitter (transmitter1)
  receiver (receiver1)
  hue (blue)
  location (plate-site home beam-site far))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech step)
(include-tech gate)
(include-tech beam-direct)
(include-tech walkability)
(include-tech recorder)


;;;; INITIALIZATION ;;;;


(define-init
  (has-location agent1 plate-site)
  (on agent1 plate1)
  (has-position plate1 plate-site)
  (has-position recorder1 home)

  (has-chroma transmitter1 blue)
  (has-chroma receiver1 blue)
  (coupled transmitter1 receiver1)
  (beam-via transmitter1 (gate1 beam-site) receiver1)
  (controls ((plate1) (receiver1)) gate1 normal)

  (traverse-via> plate-site () home)
  (traverse-via home () beam-site)
  (traverse-via home ((gate1)) far))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper held-gate-after (state &rest actions)
  "STATE after ACTIONS, each of which must be legal."
  (dolist (action actions state)
    (multiple-value-bind (next-state valid-p diagnostic)
        (apply-action-to-state action state nil)
      (unless valid-p
        (error "Held gate test action failed: ~S (~S)" action diagnostic))
      (setf state next-state))))


(define-test-helper held-gate-at-home ()
  "The state with agent1 at HOME, and gate1 held open by the beam alone."
  (held-gate-after *start-state*
                   '(move agent1 ((step (plate-site plate1) nil (plate-site ground))))
                   '(move agent1 ((walk plate-site nil home)))))


(define-test-helper held-gate-views (state)
  "Whether gate1 is open in STATE, first to the live agent and then to its ghost."
  (let ((facts (database state)))
    (list (not (null (member '(open gate1) facts :test #'equal)))
          (not (null (member '(recording-open gate1) facts :test #'equal))))))


(define-test-claim recorder-copies-held-gate
  ;; Open to both at the start.  The live agent cutting the beam closes gate1 to itself
  ;; alone, and for good; the ghost cutting it closes gate1 to both.
  (let ((started (held-gate-after (held-gate-at-home) '(start-recorder agent1))))
    (and (equal (held-gate-views started) '(t t))
         (equal (held-gate-views
                  (held-gate-after started
                                   '(move agent1 ((walk home nil beam-site)))
                                   '(move agent1 ((walk beam-site nil home)))))
                '(nil t))
         (equal (held-gate-views
                  (held-gate-after started
                                   '(move agent1* ((walk home nil beam-site)))
                                   '(move agent1* ((walk beam-site nil home)))))
                '(nil nil)))))


(define-test-claim recorder-copies-closed-gate
  ;; Nothing is opened that was closed when recording started.
  (equal (held-gate-views
           (held-gate-after (held-gate-at-home)
                            '(move agent1 ((walk home nil beam-site)))
                            '(move agent1 ((walk beam-site nil home)))
                            '(start-recorder agent1)))
         '(nil nil)))


(define-test-claim next-cycle-copies-held-gate
  ;; A second recording copies gate1 as it then is, not as the first one left it.
  (let ((cancelled (held-gate-after (held-gate-at-home)
                                    '(start-recorder agent1)
                                    '(move agent1 ((walk home nil beam-site)))
                                    '(move agent1 ((walk beam-site nil home)))
                                    '(cancel-playback agent1))))
    (equal (held-gate-views (held-gate-after cancelled '(start-recorder agent1)))
           '(nil nil))))


;;;; GOAL ;;;;


(define-goal
  (has-location agent1* far))
