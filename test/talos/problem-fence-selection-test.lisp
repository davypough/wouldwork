;;; Filename: problem-fence-selection-test.lisp

;;; A fence is a wall of iron bars.  Terminus selection sees through it, as through a gate,
;;; but in every other respect it is a wall: ordinary sight, jammer and mine sight, and beams
;;; stop at it (told by D, 2026-12-11).  fence1 and wall1 are both 4 high, the default:
;;;
;;;   agent1, on the ground at HERE, selects transmitter1 through fence1;
;;;   agent2, on the ground at ASIDE, cannot select transmitter2 through wall1;
;;;   from HERE, transmitter1 is out of ordinary, elevated and beam sight.
;;;
;;; Expected minimum path length: one -- agent1 selects transmitter1.

(in-package :ww)


(ww-set *problem-name* fence-selection-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 1)

(setf *expected-min-length* 1)


;;;; TYPES ;;;;


(define-types
  agent (agent1 agent2)
  location (here aside)
  wall (fence1 wall1)
  connector (connector1 connector2)
  transmitter (transmitter1 transmitter2)
  hue (blue))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech beam-relay)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  (location-coords> here 0 0)
  (location-coords> aside 0 10)
  (wall-segment> fence1 1 -3 1 3)
  (fence fence1)
  (wall-segment> wall1 1 7 1 13)
  (apparatus-coords> transmitter1 10 0)
  (apparatus-coords> transmitter2 10 10)
  (has-chroma transmitter1 blue)
  (has-chroma transmitter2 blue)

  (has-location agent1 here)
  (holding agent1 connector1)

  (has-location agent2 aside)
  (holding agent2 connector2))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-claim selection-through-fence
  (connectable-terminus *start-state* 'agent1 'here 'connector1 'transmitter1))


(define-test-claim no-selection-through-wall
  (not (connectable-terminus *start-state* 'agent2 'aside 'connector2 'transmitter2)))


(define-test-claim fence-stops-other-sight
  (not (visible *start-state* 'here 'transmitter1))
  (not (elevation-visible-for-object *start-state* nil 'here 3/2 'transmitter1 1))
  (not (beam-visible *start-state* 'here 1 'transmitter1 1)))


;;;; GOAL ;;;;


(define-goal
  (selected connector1 transmitter1))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-query-mutation selection-stopped-by-fences potentially-visible
  (?location location ?near-elevation ?object visibility-object ?far-elevation)
  (do (assign $visible nil)
      (if (bind (los-via ?location $occluders ?object))
        (do (assign $crossings (los-barrier-crossings ?location ?object))
            (assign $visible
                    (or (eql $crossings :unrecorded)
                        (ww-loop for $crossing in $crossings
                                 always (or (eql (first $crossing) :gate)
                                            (barrier-crossing-clear-for-object
                                              nil $crossing ?near-elevation ?far-elevation)))))))
      $visible)
  "Treats a fence as any other wall in selection sight.  agent1 can then not select
   transmitter1, and this characterization fails.")


(define-query-mutation fences-pass-every-sight barrier-crossing-clear-for-object
  (?view ?crossing ?near-elevation ?far-elevation)
  (do (assign $kind (first ?crossing))
      (assign $barrier (second ?crossing))
      (assign $parameter (third ?crossing))
      (assign $crossing-elevation
              (+ ?near-elevation
                 (* $parameter (- ?far-elevation ?near-elevation))))
      (if (or (and (eql $kind :gate)
                   (gate-open-for-object ?view $barrier))
              (and (eql $kind :wall)
                   (fence $barrier)))
        t
        (do (mv-assign ($base-elevation $top-elevation) (barrier-span ?crossing))
            (or (< $crossing-elevation $base-elevation)
                (> $crossing-elevation $top-elevation)))))
  "Lets elevated and beam sight through a fence too.  Then transmitter1 is in jammer and beam
   sight from HERE, and this characterization fails.")
