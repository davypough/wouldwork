;;; Filename: problem-stream-places-test.lisp

;;; Places inside a wall stream (Missing 7 of the technology review).  A location may lie
;;; anywhere inside a stream's band; the agent walks in or out only while the stream is
;;; off, and a running stream carries what stands there downstream to the first thing that
;;; stops it: a closed gate's GATE-STOP, else the stream's end (told by D, objects, Wall
;;; blower; Ask 9).
;;;
;;; Three lanes, parted by walls at x 12 and x 24.  In each a wall blower is aimed down the
;;; lane from (x,20) to (x,4); the boundary at y 24 is each stream's backstop, and the band
;;; is 3 m wide.
;;;
;;; Gate lane (x 0-12).  Uncontrolled BLOWER-A runs; GATE-A, closed, crosses the lane at
;;; y 12, with its stop GATE-FRONT-A (6,13).  BOX-A1 starts at MID-A (6,17), above the gate,
;;; and is carried to GATE-FRONT-A; BOX-A2 starts at PAST-A (6,8), below it, and is carried
;;; to DEST-A; BOX-A3 starts at GATE-FRONT-A and stays.
;;;
;;; Open-gate lane (x 24-36).  GATE-C is held open by its inverted, unpressed PLATE-C, so
;;; BLOWER-C carries BOX-C1 from GATE-FRONT-C (30,13) and BOX-C2 from MID-C (30,17) on to
;;; DEST-C.
;;;
;;; Walking lane (x 12-24).  BLOWER-B runs while AGENT4 stands on PLATE-B at PLATE-SITE-B
;;; (22,20).  AGENT3 at SIDE-B (14,16) wants MID-B (18,16), inside the stream.
;;;
;;; Expected minimum path length: two -- AGENT4 steps off PLATE-B, stopping BLOWER-B; AGENT3
;;; walks into the dead stream.  One step means the agent walked into a running stream.

(in-package :ww)


(ww-set *problem-name* stream-places-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 3)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (agent3 agent4)
  location (swept-a mid-a gate-front-a past-a dest-a
            swept-b mid-b side-b plate-site-b dest-b
            swept-c mid-c gate-front-c dest-c plate-site-c)
  wall-blower (blower-a blower-b blower-c)
  gate (gate-a gate-c)
  pressure-plate (plate-b plate-c)
  box (box-a1 box-a2 box-a3 box-c1 box-c2)
  wall (separator-ab separator-bc))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech wall-blower)
(include-tech gate)
(include-tech plate)
(include-tech step)
(include-tech box)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall
    ((0 0) (36 0) (36 24) (0 24) (0 0)))
  (wall-segment> separator-ab 12 0 12 24)
  (wall-segment> separator-bc 24 0 24 24)
  ;; Gate lane.
  (location-coords> swept-a 6 20)
  (location-coords> mid-a 6 17)
  (location-coords> gate-front-a 6 13)
  (location-coords> past-a 6 8)
  (location-coords> dest-a 6 4)
  (gate-segment> gate-a 0 12 12 12)
  (has-position blower-a swept-a)
  (aimed-at blower-a dest-a)
  (gate-stop blower-a gate-a gate-front-a)
  (has-location box-a1 mid-a)
  (has-location box-a2 past-a)
  (has-location box-a3 gate-front-a)
  ;; Walking lane.
  (location-coords> swept-b 18 20)
  (location-coords> mid-b 18 16)
  (location-coords> side-b 14 16)
  (location-coords> plate-site-b 22 20)
  (location-coords> dest-b 18 4)
  (has-position blower-b swept-b)
  (aimed-at blower-b dest-b)
  (has-position plate-b plate-site-b)
  (controls ((plate-b)) blower-b normal)
  (has-location agent4 plate-site-b)
  (on agent4 plate-b)
  (has-location agent3 side-b)
  ;; Open-gate lane.
  (location-coords> swept-c 30 20)
  (location-coords> mid-c 30 17)
  (location-coords> gate-front-c 30 13)
  (location-coords> dest-c 30 4)
  (location-coords> plate-site-c 34 20)
  (gate-segment> gate-c 24 12 36 12)
  (has-position blower-c swept-c)
  (aimed-at blower-c dest-c)
  (gate-stop blower-c gate-c gate-front-c)
  (has-position plate-c plate-site-c)
  (controls ((plate-c)) gate-c inverted)
  (has-location box-c1 gate-front-c)
  (has-location box-c2 mid-c))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper stream-places-family (from to)
  "The walking family from FROM to TO, from either TRAVERSE-VIA or TRAVERSE-VIA>."
  (loop for (relation source family destination) in (list-static-db)
        when (and (member relation '(traverse-via traverse-via>))
                  (eq source from)
                  (eq destination to))
          return family))


(define-test-claim stream-places-walking
  ;; Places in a stream are locations of that stream, and walking in from beside it names
  ;; the stream.
  (member '(in-stream> mid-a blower-a) (list-static-db) :test #'equal)
  (member '(in-stream> gate-front-c blower-c) (list-static-db) :test #'equal)
  (equal (stream-places-family 'side-b 'mid-b) '((blower-b))))


(define-test-claim stream-places-carried
  ;; Each box ends at the first stop downstream of where it started.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(turning blower-a) facts :test #'equal)
         (not (member '(open gate-a) facts :test #'equal))
         (member '(has-location box-a1 gate-front-a) facts :test #'equal)
         (member '(has-location box-a2 dest-a) facts :test #'equal)
         (member '(has-location box-a3 gate-front-a) facts :test #'equal)
         (member '(open gate-c) facts :test #'equal)
         (member '(has-location box-c1 dest-c) facts :test #'equal)
         (member '(has-location box-c2 dest-c) facts :test #'equal))))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-update-mutation stream-places-faced-only sweep-occupants-away!
  (?drive (either wall-gears wall-blower))
  (do (bind (has-position ?drive $swept))
      (bind (aimed-at ?drive $destination))
      (assign $stopping-gate nil)
      (assign $gate-location nil)
      (if (bind (gate-stop ?drive $gate $in-front))
        (do (assign $stopping-gate $gate)
            (assign $gate-location $in-front)))
      (assign $stream (blower-elevation ?drive))
      (doall (?x support-occupant)
        (if (and (bind (has-location ?x $x-location))
                 (or (eql $x-location $swept)
                     (eql $x-location $gate-location))
                 (blower-active-for-object ?x ?drive)
                 (< (base ?x) $stream)
                 (<= $stream (top ?x)))
          (if (and $stopping-gate
                   (not (gate-open-for-object ?x $stopping-gate)))
            (if (eql $x-location $swept)
              (carry-on-stream! ?x $gate-location))
            (carry-on-stream! ?x $destination)))))
  "Sweeps only the faced location and the gate stop, as before the fix.  BOX-A1, BOX-A2 and
   BOX-C2 then stay where they started, and the carried claim fails.")


;;;; GOAL ;;;;


(define-goal
  (has-location agent3 mid-b))
