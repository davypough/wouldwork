;;; Filename: -stream-passability.lisp

;;; Stream passability substrate: the walking-side model of a wall fan's air stream.
;;; Overrides -passability.lisp's actor-aware STREAM-OBSTACLE-CLEAR hook: a drive passes
;;; unless it has a removable or built-in fan and turns in the walking agent's
;;; environmental view.  Ordinary actors read playback TURNING; recorder ghosts read the
;;; recording shadow.  Vacant or stopped gears are clear.
;;;
;;; Also supplies the stream geometry to -walkability-coordinates' derivation by
;;; redefining WALKABILITY-COORDINATES-STREAM-SPECS: one spec per wall drive, from
;;; the gears' HAS-POSITION location (the swept location), the AIMED-AT destination,
;;; both locations' LOCATION-COORDS> coordinates, and the stream's width -- 3 units
;;; by default, overridable per gears with a (STREAM-WIDTH gears w) fact, the same
;;; default-with-override convention as elevation.  The derivation turns each spec
;;; into a barred band: center line from the backstop wall behind the fan to the
;;; destination, widened by half the width each side -- see -walkability-
;;; coordinates.lisp's header for the band, curtain, and ride semantics.
;;;
;;; Layering: -walkability-coordinates cannot gather the specs itself -- HAS-POSITION
;;; and AIMED-AT belong to -gears-fan, which walking must not depend on.  So this
;;; file, nested by wall-blower (the only mounting whose stream runs horizontally
;;; across walkable ground), nests -gears-fan and REDEFINES WALKABILITY-COORDINATES-
;;; STREAM-SPECS whole, the same way it overrides STREAM-OBSTACLE-CLEAR by name --
;;; nesting a file guarantees its original definitions always splice before this one
;;; regardless of the problem's include order, so a later DEFINE-QUERY for the same
;;; name always wins.
;;;
;;; REQUIRES:
;;;   nested    : -passability (stream-obstacle-clear's null default, all-clear);
;;;               -gears-fan (gears types, mounted-on, blowing, has-position, aimed-at);
;;;               -walkability-coordinates (the derivation and the stream-specs default)
;;; PROVIDES:
;;;   relations : (stream-width (either wall-gears wall-blower) $rational) -- optional override
;;;               of the 3-unit default stream width
;;;   queries   : stream-obstacle-clear  --  overrides -passability's null default;
;;;               stream-misses-walker  --  overrides -passability's null default: a wall
;;;               stream wholly above or below a walker bars no walk;
;;;               stream-ride-landing  --  overrides -passability's null default: where a
;;;               wall stream ridden in from the side lands the agent;
;;;               walkability-coordinates-stream-specs  --  redefinition gathering
;;;               one spec per wall drive;
;;;               wall-stream-first-screen  --  the first screen a wall drive's stream
;;;               crosses downstream of a place in it, read by wall-blower and
;;;               stationary-mine to find where a struck object stops
;;;               wall-stream-first-closed-gate  --  likewise the first gate closed in
;;;               an object's view
;;;   function  : stream-first-segment-crossed (exact crossing arithmetic)

(include-tech -passability)
(include-tech -gears-fan)
(include-tech -walkability-coordinates)
(include-tech -stream-passability-init-checks)

(in-package :ww)


(define-static-relations
  (stream-width (either wall-gears wall-blower) $rational))  ;optional; a wall stream is 3 units wide unless overridden


(define-query stream-obstacle-clear
    (?agent agent
     ?obstacle (either floor-gears wall-gears angled-gears
                       floor-blower wall-blower angled-blower))
  ;; A removable or fixed blower bars this actor exactly when active in that view.
  (not (blower-active-for-object ?agent ?obstacle)))


(define-query stream-misses-walker (?agent agent ?obstacle ?level)
  ;; Whether ?OBSTACLE is a wall drive whose stream passes wholly above or below ?AGENT
  ;; standing at ?LEVEL: it strikes an agent there iff ?LEVEL < stream <= ?LEVEL + the
  ;; agent's height, as the sweep strikes a body.  Anything below a stream passes freely
  ;; (told by D, 2026-12-10; Differs 18 of the technology review).
  (and (or (wall-gears ?obstacle)
           (wall-blower ?obstacle))
       (do (assign $stream (blower-elevation ?obstacle))
           (not (and (< ?level $stream)
                     (<= $stream (+ ?level (object-height ?agent))))))))


(define-query stream-ride-landing (?agent agent ?destination ?level)
  ;; The clear flush support -- a plate, or a fan on the floor -- that a wall stream ending at
  ;; ?DESTINATION lands ?AGENT on, when the stream runs for the agent and would strike it
  ;; stepping in at ?LEVEL; NIL otherwise.  An agent riding in from the side lands there as
  ;; one swept from in front does (told by D, 2026-12-10; Differs 19 of the technology
  ;; review).
  (do (assign $landing nil)
      (doall (?drive (either wall-gears wall-blower))
        (if (and (bind (aimed-at ?drive $end))
                 (eql $end ?destination)
                 (blower-active-for-object ?agent ?drive)
                 (not (stream-misses-walker ?agent ?drive ?level)))
          (assign $landing (landing-support ?destination ?agent
                                            (location-elevation ?destination)))))
      $landing))


(define-query walkability-coordinates-stream-specs ()
  ;; One (gears swept-location destination sx sy dx dy width) spec per wall-gears, for
  ;; -walkability-coordinates' band derivation.  Missing position, aim, or
  ;; coordinates error immediately -- a wall fan without a located stream is an
  ;; authoring mistake in a coordinate-driven problem.  Only called by
  ;; DERIVE-WALKING-FROM-SEGMENTS, so a problem without segment geometry (hand-
  ;; authored walking traverse-via facts) never evaluates it.
  (do (assign $specs nil)
      (doall (?g (either wall-gears wall-blower))
        (do (if (not (bind (has-position ?g $swept-location)))
              (error "Wall-gears ~A has no HAS-POSITION swept location." ?g))
            (if (not (bind (aimed-at ?g $destination)))
              (error "Wall-gears ~A has no AIMED-AT destination." ?g))
            (if (not (bind (location-coords> $swept-location $sx $sy)))
              (error "The swept location ~A of ~A has no LOCATION-COORDS> coordinates."
                     $swept-location ?g))
            (if (not (bind (location-coords> $destination $dx $dy)))
              (error "The destination ~A of ~A has no LOCATION-COORDS> coordinates."
                     $destination ?g))
            (assign $width (if (bind (stream-width ?g $override)) $override 3))
            (push (list ?g $swept-location $destination $sx $sy $dx $dy $width) $specs)))
      $specs))


(define-query wall-stream-first-screen (?drive (either wall-gears wall-blower) ?from location)
  ;; The first screen ?drive's stream crosses downstream of ?FROM, a place in it: on the
  ;; open center line from ?FROM's point on it to the aimed-at location.  NIL when it
  ;; crosses none, or a location has no coordinates.
  (do (assign $screen nil)
      (if (and (bind (has-position ?drive $swept))
               (bind (aimed-at ?drive $destination))
               (bind (location-coords> $swept $sx $sy))
               (bind (location-coords> ?from $fx $fy))
               (bind (location-coords> $destination $x2 $y2)))
        (assign $screen (stream-first-segment-crossed (if (= $sy $y2) $fx $sx)
                                                      (if (= $sy $y2) $sy $fy)
                                                      $x2 $y2
                                                      (screen-segment-records))))
      $screen))


(define-query wall-stream-first-closed-gate
    (?drive (either wall-gears wall-blower) ?from location ?object)
  ;; The first gate closed in ?OBJECT's view that ?drive's stream crosses downstream of
  ;; ?FROM, measured as for WALL-STREAM-FIRST-SCREEN.  NIL when there is none, or a location
  ;; has no coordinates.
  (do (assign $closed-gate nil)
      (if (and (bind (has-position ?drive $swept))
               (bind (aimed-at ?drive $destination))
               (bind (location-coords> $swept $sx $sy))
               (bind (location-coords> ?from $fx $fy))
               (bind (location-coords> $destination $x2 $y2)))
        (do (assign $records nil)
            (ww-loop for $record in (gate-segment-records)
                     do (if (not (gate-open-for-object ?object (first $record)))
                          (push $record $records)))
            (assign $closed-gate
                    (stream-first-segment-crossed (if (= $sy $y2) $fx $sx)
                                                  (if (= $sy $y2) $sy $fy)
                                                  $x2 $y2
                                                  $records))))
      $closed-gate))


(defun stream-first-segment-crossed (x1 y1 x2 y2 records)
  "The screen or gate of RECORDS, each (object x3 y3 x4 y4), that the open line from
   (X1 Y1) to (X2 Y2) crosses first, a segment's own endpoints counting as crossed; NIL
   when it crosses none.  The same test as -stream-passability-init-checks'
   INIT-STREAM-FIRST-CROSSING.  Exact rational arithmetic."
  (let ((first nil)
        (first-along nil))
    (loop for (object x3 y3 x4 y4) in records
          do (let* ((dx1 (- x2 x1))
                    (dy1 (- y2 y1))
                    (dx2 (- x4 x3))
                    (dy2 (- y4 y3))
                    (denominator (- (* dx1 dy2) (* dy1 dx2))))
               (unless (zerop denominator)
                 (let ((along (/ (- (* (- x3 x1) dy2) (* (- y3 y1) dx2)) denominator))
                       (across (/ (- (* (- x3 x1) dy1) (* (- y3 y1) dx1)) denominator)))
                   (when (and (< 0 along 1)
                              (<= 0 across 1)
                              (or (null first-along) (< along first-along)))
                     (setf first object
                           first-along along))))))
    first))
