;;; Filename: problem-ghost-gate-reach-test.lisp

;;; A ghost follows its recorded script, so it reaches through a gate as that gate was when
;;; recorded, whatever has changed since (D, 2026-12-10, of walking; A's reading for reach).
;;; weight1 presses plate1 in playback but was not there during the recording, so gate1 is
;;; closed to real objects and open to ghosts, and gate2 is the other way round.  Every agent
;;; stands at NEAR, with FAR1 and switch1 within reach through gate1, and FAR2 and switch2
;;; through gate2:
;;;
;;;   a ghost takes, sets down, jams and toggles through gate1 but not gate2;
;;;   a real agent does so through gate2 but not gate1.
;;;
;;; Expected minimum path length: one -- agent1* picks up box1* through gate1.

(in-package :ww)


(ww-set *problem-name* ghost-gate-reach-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 1)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent1* agent2 agent2* agent3 agent3* agent4 agent4* agent5 agent5*
         agent6 agent6*)
  recorder (recorder1)
  pressure-plate (plate1)
  gate (gate1 gate2 gate3)
  switch (switch1 switch2)
  box (box1 box1* box2 box2* box3 box3* weight1 weight1*)
  connector (connector1 connector1*)
  jammer (jammer1 jammer1*)
  tray (tray1 tray1*)
  fan (fan1 fan1*)
  location (near far1 far2 depot))


;;;; TECHNOLOGY INCLUDES ;;;;


;; This characterizes reach without installing the public recorder policy.
(include-tech -recorder-gate-shadow)
(include-tech -recorder-init-checks)
(include-tech -gears-fan)
(include-tech plate)
(include-tech gate)
(include-tech box)
(include-tech tray)
(include-tech jammer)
(include-tech beam-relay)
(include-tech switch)
(include-tech reachability)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  (recording-in-progress)
  (has-position recorder1 depot)

  ;; agent1 is empty-handed.  The others each hold one kind of object.
  (has-location agent1 near)
  (has-location agent1* near)
  (has-location agent2 near)
  (holding agent2 box3)
  (has-location agent2* near)
  (holding agent2* box3*)
  (has-location agent3 near)
  (holding agent3 connector1)
  (has-location agent3* near)
  (holding agent3* connector1*)
  (has-location agent4 near)
  (holding agent4 jammer1)
  (has-location agent4* near)
  (holding agent4* jammer1*)
  (has-location agent5 near)
  (holding agent5 tray1)
  (has-location tray1 near)
  (has-location agent5* near)
  (holding agent5* tray1*)
  (has-location tray1* near)
  (has-location agent6 near)
  (holding agent6 fan1)
  (has-location agent6* near)
  (holding agent6* fan1*)

  (has-location box1 far1)
  (has-location box1* far1)
  (has-location box2 far2)
  (has-location box2* far2)

  (has-position plate1 depot)
  (has-location weight1 depot)
  (on weight1 plate1)
  (controls ((plate1)) gate1 inverted)
  (controls ((plate1)) gate2 normal)

  (apparatus-coords> switch1 0 0)
  (apparatus-coords> switch2 0 0)
  (reach-via near (gate1) far1)
  (reach-via near (gate1) switch1)
  (reach-via near (gate2) far2)
  (reach-via near (gate2) switch2)
  (los-via near () gate3)
  (los-via far1 () gate3)
  (los-via far2 () gate3))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper gate-reach-actions (site switch box)
  "Every kind of manipulation by a real agent at SITE, SWITCH and BOX."
  `((pickup-box agent1 ,box)
    (toggle-switch agent1 ,switch)
    (put-box agent2 box3 ,site)
    (put-connector agent3 connector1 ,site)
    (put-jammer agent4 jammer1 ,site)
    (jam-target agent4 gate3 ,site)
    (put-tray agent5 tray1 ,site)
    (put-fan agent6 fan1 ,site)))


(define-test-helper gate-reach-ghost-actions (site switch box)
  "The same manipulations by the ghosts."
  (sublis '((agent1 . agent1*) (agent2 . agent2*) (agent3 . agent3*) (agent4 . agent4*)
            (agent5 . agent5*) (agent6 . agent6*) (box1 . box1*) (box2 . box2*)
            (box3 . box3*) (connector1 . connector1*) (jammer1 . jammer1*)
            (tray1 . tray1*) (fan1 . fan1*))
          (gate-reach-actions site switch box)))


(define-test-helper gate-reach-action-applicable-p (probe)
  "Whether the action named in PROBE accepts the rest of PROBE in the start state."
  (let ((action (find (first probe) *actions* :key #'action.name)))
    (unless (member (rest probe) (get-precondition-args action *start-state*) :test #'equal)
      (error "Not a possible action: ~S" probe))
    (apply (action.pre-defun-name action) *start-state* (rest probe))))


(define-test-claim ghost-reaches-through-gates-as-recorded
  (every #'gate-reach-action-applicable-p (gate-reach-ghost-actions 'far1 'switch1 'box1))
  (notany #'gate-reach-action-applicable-p (gate-reach-ghost-actions 'far2 'switch2 'box2)))


(define-test-claim real-agent-reaches-through-gates-as-they-are
  (every #'gate-reach-action-applicable-p (gate-reach-actions 'far2 'switch2 'box2))
  (notany #'gate-reach-action-applicable-p (gate-reach-actions 'far1 'switch1 'box1)))


;;;; GOAL ;;;;


(define-goal
  (and (not (open gate1))
       (open gate2)
       (holding agent1* box1*)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation ghost-reaches-through-gates-as-they-are reachable-clear
  (?view ?barrier gate)
  (do ?view
      (and (gate ?barrier)
           (open ?barrier)))
  "Judges a ghost's reach by the gates as they are now.  Then gate1 stops agent1*, and this
   characterization fails.")


(define-query-mutation everyone-reaches-through-gates-as-recorded reachable-clear
  (?view ?barrier gate)
  (do ?view
      (and (gate ?barrier)
           (recording-shadow-gate-open ?barrier)))
  "Judges a real agent's reach by the gates as recorded.  Then gate2 stops agent1, and this
   characterization fails.")
