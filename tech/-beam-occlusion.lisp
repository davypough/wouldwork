;;; Filename: -beam-occlusion.lisp

;;; Beam occlusion substrate: whether a beam-blocking object at a given location intersects
;;; a given beam elevation.  Factored out of beam-direct so the same elevation-aware test is
;;; available to any beam or sightline capability that needs it, not just the direct
;;; transmitter -> receiver corridor -- visibility becomes a second consumer once its own
;;; sightline occluder lists gain location entries alongside gates.
;;;
;;; REQUIRES:
;;;   types  : location, agent  --  box, jammer, connector are declared optional wherever
;;;            the including tech (beam-direct today) declares them; not redeclared here,
;;;            mirroring how -support-occupancy.lisp's own composite types work
;;;   nested : -vertical (base, top, and has-location through its location role;
;;;            base chains through box/fan support while plate support does not raise);
;;;            -recording-shadow-policy (recording-side object presence);
;;;            -position (has-position) and -plate-types (plate), for the agent's stance
;;; PROVIDES:
;;;   types    : beam-blocker (either agent box jammer connector stationary-mine pedestal axe)  --
;;;              what can occlude a beam or sightline at a location: a movable body by its
;;;              HAS-LOCATION, a pedestal by its HAS-POSITION
;;;   queries  : beam-blocker-occludes-location,
;;;              beam-blocker-occludes-location-for-object, beam-blocker-spans-elevation,
;;;              agent-clear-of-beams
;;;
;;; An agent's body blocks at its location except (told by D, 2026-12-14): while DEPARTING
;;; within a move; standing on the floor at a location that holds a plate, off the plate;
;;; and standing on a plate in the STANDING-CLEAR stance (step's SHIFT-STANCE).  An agent on
;;; a box blocks as before.  Visibility reads the same test, so sightlines agree with beams.
;;; A standing tree (tree.lisp) blocks every beam over its location, at any height; a felled
;;; one blocks nothing.  It is not a BEAM-BLOCKER, which needs a base and a top.  An axe
;;; blocks across its 0.1 m span, so one lying on a box top reaches a beam just above the
;;; box (told by D, 2026-12-18, escort-mission transmitter1 at 1.1 m).

(include-tech -vertical)
(include-tech -recording-shadow-policy)
(include-tech -position)
(include-tech -plate-types)

(in-package :ww)


(define-optional-types pedestal tree axe)


(define-types
  beam-blocker (either agent box jammer connector stationary-mine pedestal axe))  ;what can block/occlude a beam or sightline


(define-query beam-blocker-occludes-location (?location location ?beam-elevation)
  ;; True iff some beam-blocker at ?location spans ?beam-elevation.  An agent DEPARTING in
  ;; the middle of a MOVE, or clear of the beams there, no longer blocks.  A standing tree
  ;; blocks at any elevation.
  (or (exists (?blocker beam-blocker)
        (and (if (pedestal ?blocker)
               (has-position ?blocker ?location)
               (has-location ?blocker ?location))
             (not (and (agent ?blocker)
                       (or (departing ?blocker)
                           (agent-clear-of-beams ?blocker ?location))))
             (beam-blocker-spans-elevation ?blocker ?beam-elevation)))
      (exists (?tree tree)
        (and (has-position ?tree ?location)
             (not (felled ?tree))))))


(define-query beam-blocker-occludes-location-for-object
    (?view ?location location ?beam-elevation)
  ;; A recording view excludes mapped live blockers that were absent while the trajectory
  ;; was recorded.  Ordinary beam evaluation includes every physical playback blocker.
  (do ?view
      (or (exists (?blocker beam-blocker)
            (and (recording-shadow-object-present ?blocker)
                 (if (pedestal ?blocker)
                   (has-position ?blocker ?location)
                   (has-location ?blocker ?location))
                 (not (and (agent ?blocker)
                           (or (departing ?blocker)
                               (agent-clear-of-beams ?blocker ?location))))
                 (beam-blocker-spans-elevation ?blocker ?beam-elevation)))
          (exists (?tree tree)
            (and (has-position ?tree ?location)
                 (not (felled ?tree)))))))


(define-query agent-clear-of-beams (?agent agent ?location location)
  ;; The agent at ?LOCATION is out of the beams there: on a plate in the STANDING-CLEAR
  ;; stance, or on the floor at a location that holds a plate, off the plate.
  (or (and (bind (on ?agent $support))
           (plate $support)
           (standing-clear ?agent))
      (and (not (bind (on ?agent $any-support)))
           (exists (?plate plate)
             (has-position ?plate ?location)))))


(define-query beam-blocker-spans-elevation (?blocker beam-blocker ?beam-elevation)
  ;; True iff ?blocker's inclusive BASE-to-TOP span covers ?beam-elevation.  BASE and TOP
  ;; chain through box/fan support; plate support is zero-thickness and does not raise it.
  (do (assign $base-level (base ?blocker))
      (and (<= $base-level ?beam-elevation)
           (<= ?beam-elevation (top ?blocker)))))
