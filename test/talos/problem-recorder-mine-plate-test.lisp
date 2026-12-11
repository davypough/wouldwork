;;; Filename: problem-recorder-mine-plate-test.lisp

;;; The ghost, and a plate the mine presses (Missing 5 of the technology review).  The
;;; recorder does not copy a mine: one real mine serves both recorder layers (told by D;
;;; stationary-mine.lisp, rule 5), so its weight on a plate counts in the ghost's view too.
;;;
;;; Uncontrolled WALL-BLOWER1 carries MINE1 from ANCHOR (0,20) onto PLATE1 at PLATE-SITE
;;; (0,4) while the initial state is built, as in leap-of-faith, where the mine rests on
;;; pressure-plate1.  PLATE1 alone opens GATE1.  The mapped agents stand at START (40,0),
;;; out of the mine's range.  Mapped LIVE-WEIGHT and GHOST-WEIGHT rest on no plate, so only
;;; the mine presses PLATE1, in both views.
;;;
;;; Expected minimum path length: 1 -- the ghost passes GATE1, open in its recording view.
;;; No solution means the recording view counted only ghosts on PLATE1, as before the fix.

(in-package :ww)


(ww-set *problem-name* recorder-mine-plate-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (live-agent ghost-agent)
  box (live-weight ghost-weight)
  recorder (recorder1)
  location (start anchor plate-site beyond)
  stationary-mine (mine1)
  wall-blower (wall-blower1)
  pressure-plate (plate1)
  gate (gate1))


;;;; TECHNOLOGY INCLUDES ;;;;


;; This characterizes the plate's recording view without installing the public recorder
;; policy, as stationary-mine-ghost-test does.
(include-tech -recorder-gate-shadow)
(include-tech -recorder-init-checks)
(include-tech plate)
(include-tech gate)
(include-tech wall-blower)
(include-tech visibility)
(include-tech stationary-mine)


;;;; INITIALIZATION ;;;;


(define-init
  (recording-copy> live-agent ghost-agent)
  (recording-copy> live-weight ghost-weight)
  (location-coords> start 40 0)
  (location-coords> anchor 0 20)
  (location-coords> plate-site 0 4)
  (location-coords> beyond 40 10)
  (has-location live-agent start)
  (has-location ghost-agent start)
  (has-location live-weight start)
  (has-location ghost-weight start)
  (has-position recorder1 start)
  (has-location mine1 anchor)
  (anchored-at mine1 anchor)
  (has-position wall-blower1 anchor)
  (aimed-at wall-blower1 plate-site)
  (has-position plate1 plate-site)
  (controls ((plate1)) gate1 normal)
  (los-via plate-site () anchor))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim recorder-mine-plate-both-views
  ;; The mine rests on PLATE1, which is down and holds GATE1 open in both views.
  (let ((facts (list-database (problem-state.idb *start-state*))))
    (and (member '(on mine1 plate1) facts :test #'equal)
         (member '(depressed plate1) facts :test #'equal)
         (member '(open gate1) facts :test #'equal)
         (member '(recording-depressed plate1) facts :test #'equal)
         (member '(recording-open gate1) facts :test #'equal))))


(define-action ghost-passes-gate1
  1
  ()
  (and (has-location ghost-agent start)
       (recording-open gate1))
  ("> ghost passes gate1, held open by the mine on plate1")
  (assert (has-location ghost-agent beyond)
          (finally (propagate-changes!))))


(define-query-mutation recorder-mine-plate-ghosts-only recording-plate-occupied
  (?plate plate)
  (exists (?occupant support-occupant)
    (and (on ?occupant ?plate)
         (or (and (recorder-cycle-closed)
                  (live-recording-object ?occupant))
             (and (not (recorder-cycle-closed))
                  (ghost-recording-object ?occupant)))))
  "Counts only the recording side's own occupants, as before the fix.  The mine then
   leaves PLATE1 up in the ghost's view and GATE1 closed to the ghost, so the claim fails
   (and the search would find no solution).")


;;;; GOAL ;;;;


(define-goal
  (has-location ghost-agent beyond))
