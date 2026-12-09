;;; Filename: problem-wall-blower-screen-test.lisp

;;; Wall-blower screen-stop regression: two isolated lanes on one floor (elevation 0).  A
;;; screen stops every object but an agent or a mine (told by D, 2026-12-07); each stream
;;; here crosses one screen, and its SCREEN-STOP names the location in front of it.
;;;
;;; Object lane (x 0).  wall-blower1 faces anchor-a (0,20) and is aimed at dest-a (0,4);
;;; screen1 crosses the stream at y 10, with stop-a (0,12) in front of it.  plate1 at dest-a
;;; alone controls the blower.  box1 and agent1, holding jammer1, stand at anchor-a; agent2
;;; stands beside plate1.  When agent2 steps onto plate1 the stream strikes box1 and agent1:
;;; box1 stops at stop-a; agent1 passes the screen to dest-a, landing on the floor since
;;; plate1 is occupied, but drops jammer1 at stop-a.
;;;
;;; Mine lane (x 10).  wall-blower2 is uncontrolled, so it carries mine1 from anchor-b
;;; (10,20) to dest-b (10,4) while the initial state is built; screen2 crosses at y 10, with
;;; stop-b (10,12) in front of it.  box2, riding the mine, is left at stop-b; the mine passes
;;; the screen to dest-b.  No agent is within the mine's range.
;;;
;;; Expected minimum solution (1 step): move agent2 onto plate1.


(in-package :ww)


(ww-set *problem-name* wall-blower-screen-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 1)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (anchor-a stop-a dest-a anchor-b stop-b dest-b)
  wall-blower (wall-blower1 wall-blower2)
  pressure-plate (plate1)
  screen (screen1 screen2)
  stationary-mine (mine1)
  jammer (jammer1)
  box (box1 box2)
)


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech step)
(include-tech wall-blower)
(include-tech jammer)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Object lane.
  (location-coords> anchor-a 0 20)
  (location-coords> stop-a 0 12)
  (location-coords> dest-a 0 4)
  (screen-segment> screen1 -3/2 10 3/2 10)
  (has-position wall-blower1 anchor-a)
  (aimed-at wall-blower1 dest-a)
  (screen-stop wall-blower1 stop-a)
  (has-position plate1 dest-a)
  (controls ((plate1)) wall-blower1 normal)
  (has-location box1 anchor-a)
  (has-location agent1 anchor-a)
  (holding agent1 jammer1)
  (has-location agent2 dest-a)

  ;; Mine lane.
  (location-coords> anchor-b 10 20)
  (location-coords> stop-b 10 12)
  (location-coords> dest-b 10 4)
  (screen-segment> screen2 17/2 10 23/2 10)
  (has-position wall-blower2 anchor-b)
  (aimed-at wall-blower2 dest-b)
  (screen-stop wall-blower2 stop-b)
  (has-location mine1 anchor-b)
  (anchored-at mine1 anchor-b)
  (has-location box2 anchor-b)
  (on box2 mine1)
  (los-via dest-b () anchor-b)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!))
)


;;;; CHARACTERIZATION ;;;;


(define-test-claim wall-blower-screen-stop-validation
  ;; A SCREEN-STOP lies on the stream before the first screen; a stream crossing a screen
  ;; may name none (the sweep errors at run time if one is needed); a stream crossing no
  ;; screen names none.
  (null
    (validate-init-literals
      '((location-coords> anchor-a 0 20 0) (location-coords> stop-a 0 12 0)
        (location-coords> dest-a 0 4 0) (screen-segment> screen1 -3/2 10 3/2 10 0)
        (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
        (screen-stop wall-blower1 stop-a))
      :checks '(stream-passability-init-check)))
  (null
    (validate-init-literals
      '((location-coords> anchor-a 0 20 0) (location-coords> dest-a 0 4 0)
        (screen-segment> screen1 -3/2 10 3/2 10 0)
        (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a))
      :checks '(stream-passability-init-check)))
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((location-coords> anchor-a 0 20 0) (location-coords> stop-a 0 12 0)
          (location-coords> dest-a 0 4 0)
          (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
          (screen-stop wall-blower1 stop-a))
        :checks '(stream-passability-init-check)))
    'init-check-failure
    :containing "crosses no screen"
    :check 'stream-passability-init-check)
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((location-coords> anchor-a 0 20 0) (location-coords> dest-a 0 4 0)
          (location-coords> stop-b 0 8 0) (screen-segment> screen1 -3/2 10 3/2 10 0)
          (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
          (screen-stop wall-blower1 stop-b))
        :checks '(stream-passability-init-check)))
    'init-check-failure
    :containing "not on the stream before screen"
    :check 'stream-passability-init-check))


(define-test-claim wall-blower-stream-first-segment-crossed
  ;; The crossing the run-time missing-stop error reads: the object lane's stream from
  ;; anchor-a (0,20) to dest-a (0,4) meets screen1 at y 10, not screen2 at x 8.5-11.5;
  ;; a stream ending short of the screen, or a parallel screen, crosses none.
  (eq (stream-first-segment-crossed 0 20 0 4 '((screen2 17/2 10 23/2 10)
                                               (screen1 -3/2 10 3/2 10)))
      'screen1)
  (null (stream-first-segment-crossed 0 20 0 12 '((screen1 -3/2 10 3/2 10))))
  (null (stream-first-segment-crossed 0 20 0 4 '((screen3 1 0 1 30)))))


(define-test-claim wall-blower-screen-stops-riding-box
  ;; Built while initializing: the mine passed screen2, box2 stayed at stop-b.
  (member '(has-location mine1 dest-b) (database *start-state*) :test #'equal)
  (member '(has-location box2 stop-b) (database *start-state*) :test #'equal)
  (not (member '(on box2 mine1) (database *start-state*) :test #'equal)))


(define-query wall-blower-screen-scenarios-valid ()
  (and
    ;; Object lane: box1 and jammer1 stopped at the screen; agent1 passed it.
    (on agent2 plate1)
    (depressed plate1)
    (turning wall-blower1)
    (has-location box1 stop-a)
    (has-location jammer1 stop-a)
    (not (holding agent1 jammer1))
    (has-location agent1 dest-a)
    (not (on agent1 plate1))

    ;; Mine lane: unchanged since initialization.
    (has-location mine1 dest-b)
    (has-location box2 stop-b)
    (not (on box2 mine1))))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation wall-blower-screen-box-rides-through stationary-mine-ride-screen-stop
  (?mine stationary-mine ?current location ?chain)
  (do ?mine ?current ?chain nil)
  "Ignores screen stops on a mine's ride.  box2 then rides the mine past screen2 to dest-b,
   failing the riding-box claim.")


(define-update-mutation wall-blower-screen-cargo-rides-through drop-held-cargo-at!
  (?agent agent ?location location)
  (do ?agent ?location nil)
  "Keeps a blown agent's held cargo through a screen.  agent1 then carries jammer1 to
   dest-a, failing the goal.")


(define-goal
  (wall-blower-screen-scenarios-valid))
