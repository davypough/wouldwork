;;; Filename: problem-recorder-barrier-test.lisp

;;; A recording barrier (Missing 1 of the technology review): a screen that ends the
;;; recording at once if the ghost or the agent passes through it (told by D, 2026-12-09
;;; and 2026-12-11; leap-of-faith's screen4).  A move through it while a cycle is open ends
;;; the cycle: by the ghost as its stop, its recording complete; by the live agent as a
;;; cancellation of playback.  Neither need be at the recorder.  When the ghost passes it,
;;; the live agent at once takes the ghost's place at the end of its move (told by D,
;;; 2026-12-12); a live agent holding something refuses that passage, since what the game
;;; does with the cargo is unknown.
;;;
;;; RECORDER1 stands at RECORDER-SITE.  SCREEN1, the barrier, lies between RECORDER-SITE and
;;; FAR; SCREEN2, an ordinary screen, between RECORDER-SITE and SIDE.  LIVE-AGENT starts at
;;; RECORDER-SITE.
;;;
;;; Expected minimum path length: two -- LIVE-AGENT starts the recorder and walks through
;;; SCREEN1, which ends the cycle with LIVE-AGENT at FAR.  When the barrier did nothing,
;;; the ghost had to stop the recorder as well: three steps.

(in-package :ww)


(ww-set *problem-name* recorder-barrier-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(ww-set *max-recorder-cycles* 1)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (live-agent ghost-agent)
  crate (crate1)  ;only as held cargo, in recorder-barrier-ghost-refuses-held-cargo
  recorder (recorder1)
  screen (screen1 screen2)
  location (recorder-site far side))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech recorder)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (recording-copy> live-agent ghost-agent)
  (recording-barrier screen1)
  (has-location live-agent recorder-site)
  (has-position recorder1 recorder-site)
  (traverse-via recorder-site ((screen1)) far)
  (traverse-via recorder-site ((screen2)) side))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper recorder-barrier-run (actions)
  "The state after applying ACTIONS, each an (action argument...) form, from the start."
  (let ((state *start-state*))
    (dolist (action actions state)
      (multiple-value-bind (next-state valid-p diagnostic)
          (apply-action-to-state action state nil)
        (unless valid-p
          (error "Recorder barrier action failed: ~S (~S)" action diagnostic))
        (setf state next-state)))))


(define-test-helper recorder-barrier-fact-p (state proposition)
  (member proposition (database state) :test #'equal))


(define-test-helper recorder-barrier-path (agent destination screen)
  "Start the recorder, then move AGENT through SCREEN to DESTINATION."
  (list '(1.0 (start-recorder live-agent))
        (list 2.0 (list 'move agent
                        (list (list 'walk 'recorder-site (list screen) destination))))))


(define-test-claim recorder-barrier-ghost-ends-cycle
  ;; The ghost's walk through SCREEN1 ends the cycle as its stop, away from the recorder,
  ;; and the live agent takes its place at FAR.
  (let ((state (recorder-barrier-run
                 (mapcar #'second (recorder-barrier-path 'ghost-agent 'far 'screen1))))
        (path (recorder-barrier-path 'ghost-agent 'far 'screen1)))
    (and (funcall (symbol-function 'recorder-cycle-ended) state)
         (recorder-barrier-fact-p state '(recorder-cycle-stopped-by-ghost))
         (recorder-barrier-fact-p state '(has-location live-agent far))
         (not (recorder-barrier-fact-p state '(has-location live-agent recorder-site)))
         (let ((cycle (first (parse-recorder-path *start-state* path))))
           (and (eq (recorder-path-cycle.ending cycle) (second path))
                (recorder-cycle-normal-stop-p *start-state* (second path))
                (validate-recorder-path-cycle *start-state* path cycle))))))


(define-test-claim recorder-barrier-live-ends-cycle
  ;; The live agent's walk through SCREEN1 ends the cycle as a cancellation, the agent at
  ;; FAR.
  (let ((state (recorder-barrier-run
                 (mapcar #'second (recorder-barrier-path 'live-agent 'far 'screen1))))
        (path (recorder-barrier-path 'live-agent 'far 'screen1)))
    (and (funcall (symbol-function 'recorder-cycle-ended) state)
         (not (recorder-barrier-fact-p state '(recorder-cycle-stopped-by-ghost)))
         (recorder-barrier-fact-p state '(has-location live-agent far))
         (eq (recorder-path-cycle.ending (first (parse-recorder-path *start-state* path)))
             (second path))
         (recorder-cycle-cancellation-p *start-state* (second path)))))


(define-test-claim recorder-barrier-ordinary-screen
  ;; An ordinary screen leaves the cycle open, and the barrier does nothing before the
  ;; recorder starts.
  (let ((state (recorder-barrier-run
                 (mapcar #'second (recorder-barrier-path 'live-agent 'side 'screen2))))
        (unstarted (recorder-barrier-run
                     '((move live-agent ((walk recorder-site (screen1) far)))))))
    (and (recorder-barrier-fact-p state '(recording-in-progress))
         (null (recorder-path-cycle.ending
                 (first (parse-recorder-path
                          *start-state*
                          (recorder-barrier-path 'live-agent 'side 'screen2)))))
         (recorder-barrier-fact-p unstarted '(has-location live-agent far))
         (not (funcall (symbol-function 'recorder-cycle-ended) unstarted)))))


(define-test-claim recorder-barrier-ghost-refuses-held-cargo
  ;; With its live agent holding something, the ghost's walk through SCREEN1 is refused.
  (let ((opened (recorder-barrier-run '((start-recorder live-agent)))))
    (add-proposition '(holding live-agent crate1) (problem-state.idb opened))
    (invalidate-problem-state-hash opened)
    (multiple-value-bind (next-state valid-p)
        (apply-action-to-state
          '(move ghost-agent ((walk recorder-site (screen1) far))) opened nil)
      (declare (ignore next-state))
      (not valid-p))))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation recorder-barrier-ignored passage-ends-recording
  (?agent ?item)
  (do ?agent ?item nil)
  "Passing a barrier ends nothing, as before the fix.  The claims fail, and the plan needs
   the ghost's stop as a third step.")


;;;; GOAL ;;;;


(define-goal
  (and (has-location live-agent far)
       (recorder-cycle-ended)))
