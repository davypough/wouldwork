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
;;;            -recording-shadow-policy (recording-side object presence)
;;; PROVIDES:
;;;   types    : beam-blocker (either agent box jammer connector stationary-mine pedestal)  --
;;;              what can occlude a beam or sightline at a location: a movable body by its
;;;              HAS-LOCATION, a pedestal by its HAS-POSITION
;;;   queries  : beam-blocker-occludes-location,
;;;              beam-blocker-occludes-location-for-object, beam-blocker-spans-elevation

(include-tech -vertical)
(include-tech -recording-shadow-policy)

(in-package :ww)


(define-optional-types pedestal)


(define-types
  beam-blocker (either agent box jammer connector stationary-mine pedestal))  ;what can block/occlude a beam or sightline


(define-query beam-blocker-occludes-location (?location location ?beam-elevation)
  ;; True iff some beam-blocker at ?location spans ?beam-elevation.  An agent DEPARTING in
  ;; the middle of a MOVE no longer blocks there.
  (exists (?blocker beam-blocker)
    (and (if (pedestal ?blocker)
           (has-position ?blocker ?location)
           (has-location ?blocker ?location))
         (not (and (agent ?blocker)
                   (departing ?blocker)))
         (beam-blocker-spans-elevation ?blocker ?beam-elevation))))


(define-query beam-blocker-occludes-location-for-object
    (?view ?location location ?beam-elevation)
  ;; A recording view excludes mapped live blockers that were absent while the trajectory
  ;; was recorded.  Ordinary beam evaluation includes every physical playback blocker.
  (do ?view
      (exists (?blocker beam-blocker)
        (and (recording-shadow-object-present ?blocker)
             (if (pedestal ?blocker)
               (has-position ?blocker ?location)
               (has-location ?blocker ?location))
             (not (and (agent ?blocker)
                       (departing ?blocker)))
             (beam-blocker-spans-elevation ?blocker ?beam-elevation)))))


(define-query beam-blocker-spans-elevation (?blocker beam-blocker ?beam-elevation)
  ;; True iff ?blocker's inclusive BASE-to-TOP span covers ?beam-elevation.  BASE and TOP
  ;; chain through box/fan support; plate support is zero-thickness and does not raise it.
  (do (assign $base-level (base ?blocker))
      (and (<= $base-level ?beam-elevation)
           (<= ?beam-elevation (top ?blocker)))))
