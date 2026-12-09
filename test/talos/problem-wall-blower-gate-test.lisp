;;; Filename: problem-wall-blower-gate-test.lisp

;;; Wall-blower gate-stop regression: three isolated lanes on one floor (elevation 0).  A
;;; closed gate across a wall stream stops whatever the stream carries; when the gate opens
;;; with the blower still on, the stream carries it on to its end (told by D, 2026-12-09).
;;; Every blower here is uncontrolled, so it runs while the initial state is built, with
;;; every gate closed.
;;;
;;; Object lane (x 0).  wall-blower1 carries box1 from anchor-a (0,20) toward dest-a (0,4);
;;; gate1 crosses the stream at y 10, so box1 stops at stop-a (0,12).  agent1 steps onto
;;; plate1, which opens gate1, and box1 goes on to dest-a.  When agent1 steps off, gate1
;;; closes behind box1, which stays at dest-a.
;;;
;;; Mine lane (x 10).  The same for mine1 with wall-blower2, gate2 and plate2, worked by
;;; agent2.
;;;
;;; Agent lane (x 20).  wall-blower3 carries agent3, holding jammer1, as far as stop-c: gate3
;;; has no controller.  Unlike a screen, the gate stops the agent with its cargo in hand.
;;;
;;; Expected minimum solution (4 steps): agent1 steps on and off plate1, agent2 steps on
;;; and off plate2.


(in-package :ww)


(ww-set *problem-name* wall-blower-gate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2 agent3)
  location (anchor-a stop-a dest-a anchor-b stop-b dest-b anchor-c stop-c dest-c
            pad-a pad-b)
  wall-blower (wall-blower1 wall-blower2 wall-blower3)
  pressure-plate (plate1 plate2)
  gate (gate1 gate2 gate3)
  stationary-mine (mine1)
  jammer (jammer1)
  box (box1)
)


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gate)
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
  (gate-segment> gate1 -3/2 10 3/2 10)
  (has-position wall-blower1 anchor-a)
  (aimed-at wall-blower1 dest-a)
  (gate-stop wall-blower1 gate1 stop-a)
  (has-location box1 anchor-a)
  (location-coords> pad-a 40 20)
  (has-position plate1 pad-a)
  (controls ((plate1)) gate1 normal)
  (has-location agent1 pad-a)

  ;; Mine lane.
  (location-coords> anchor-b 10 20)
  (location-coords> stop-b 10 12)
  (location-coords> dest-b 10 4)
  (gate-segment> gate2 17/2 10 23/2 10)
  (has-position wall-blower2 anchor-b)
  (aimed-at wall-blower2 dest-b)
  (gate-stop wall-blower2 gate2 stop-b)
  (has-location mine1 anchor-b)
  (anchored-at mine1 anchor-b)
  (location-coords> pad-b 40 4)
  (has-position plate2 pad-b)
  (controls ((plate2)) gate2 normal)
  (has-location agent2 pad-b)
  (los-via dest-b () anchor-b)

  ;; Agent lane.
  (location-coords> anchor-c 20 20)
  (location-coords> stop-c 20 12)
  (location-coords> dest-c 20 4)
  (gate-segment> gate3 37/2 10 43/2 10)
  (has-position wall-blower3 anchor-c)
  (aimed-at wall-blower3 dest-c)
  (gate-stop wall-blower3 gate3 stop-c)
  (has-location agent3 anchor-c)
  (holding agent3 jammer1)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!))
)


;;;; CHARACTERIZATION ;;;;


(define-test-claim wall-blower-closed-gate-stops-all
  ;; Built while initializing, with every gate closed.  (The goal checks agent3's cargo.)
  (member '(has-location box1 stop-a) (database *start-state*) :test #'equal)
  (member '(has-location mine1 stop-b) (database *start-state*) :test #'equal)
  (member '(has-location agent3 stop-c) (database *start-state*) :test #'equal))


(define-test-claim wall-blower-gate-stop-validation
  ;; A GATE-STOP names the first gate on the stream and a location before it, and one drive
  ;; does not also name a SCREEN-STOP.
  (null
    (validate-init-literals
      '((location-coords> anchor-a 0 20 0) (location-coords> stop-a 0 12 0)
        (location-coords> dest-a 0 4 0) (gate-segment> gate1 -3/2 10 3/2 10 0)
        (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
        (gate-stop wall-blower1 gate1 stop-a))
      :checks '(stream-passability-init-check)))
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((location-coords> anchor-a 0 20 0) (location-coords> stop-a 0 12 0)
          (location-coords> dest-a 0 4 0)
          (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
          (gate-stop wall-blower1 gate1 stop-a))
        :checks '(stream-passability-init-check)))
    'init-check-failure
    :containing "the first gate its stream crosses is NIL"
    :check 'stream-passability-init-check)
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((location-coords> anchor-a 0 20 0) (location-coords> stop-a 0 8 0)
          (location-coords> dest-a 0 4 0) (gate-segment> gate1 -3/2 10 3/2 10 0)
          (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
          (gate-stop wall-blower1 gate1 stop-a))
        :checks '(stream-passability-init-check)))
    'init-check-failure
    :containing "not on the stream before gate"
    :check 'stream-passability-init-check)
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((location-coords> anchor-a 0 20 0) (location-coords> stop-a 0 12 0)
          (location-coords> dest-a 0 4 0) (gate-segment> gate1 -3/2 10 3/2 10 0)
          (screen-segment> screen1 -3/2 6 3/2 6 0)
          (has-position wall-blower1 anchor-a) (aimed-at wall-blower1 dest-a)
          (gate-stop wall-blower1 gate1 stop-a) (screen-stop wall-blower1 stop-a))
        :checks '(stream-passability-init-check)))
    'init-check-failure
    :containing "both a SCREEN-STOP and a GATE-STOP"
    :check 'stream-passability-init-check))


(define-query wall-blower-gate-scenarios-valid ()
  (and
    (has-location box1 dest-a)
    (not (open gate1))
    (has-location mine1 dest-b)
    (not (open gate2))
    (has-location agent3 stop-c)
    (holding agent3 jammer1)))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation wall-blower-gate-mine-rides-through
  stationary-mine-chain-to-closed-gate
  (?mine stationary-mine ?current location ?chain)
  (do ?mine ?current ?chain)
  "Ignores closed gates on a mine's ride.  mine1 then reaches dest-b while the initial
   state is built, failing the closed-gate claim.")


(define-update-mutation wall-blower-gate-stays-stopped sweep-occupants-away!
  (?drive (either wall-gears wall-blower))
  (do (bind (has-position ?drive $swept))
      (doall (?x support-occupant)
        (if (and (not (stationary-mine ?x))
                 (bind (has-location ?x $x-location))
                 (eql $x-location $swept)
                 (bind (gate-stop ?drive $gate $in-front)))
          (carry-on-stream! ?x $in-front))))
  "Never carries a stopped object on after its gate opens.  box1 then stays at stop-a and
   no plan reaches the goal.")


(define-goal
  (wall-blower-gate-scenarios-valid))
