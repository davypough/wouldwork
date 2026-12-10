;;; Filename: -beam-los-coordinates.lisp

;;; Beam LOS coordinates substrate: derives LOS-VIA
;;; from raw WALL-SEGMENT>/EDGE-SEGMENT>/GATE-SEGMENT>/BOUNDARY-WALL segment geometry, for a
;;; problem that would rather author 2D positions than hand-list sightlines.  Nested under
;;; visibility.lisp (the owner of the LOS relations derived here) and beam-crossing.lisp (via
;;; -beam-crossing-coordinates, which re-nests it only to guarantee splice order), so it is
;;; always present wherever either is included; entirely inert unless the problem actually
;;; asserts WALL-SEGMENT>, EDGE-SEGMENT>, or BOUNDARY-WALL, so a problem that hand-authors its own LOS-VIA
;;; facts instead is unaffected.  No problem currently
;;; takes that hand-authored path -- corner-topo and claustro-topo both supply WALL-SEGMENT>
;;; facts and derive.  Walls, edges, gates, and boundary segments retain their static 2D
;;; crossings for runtime vertical-clearance checks.  Edges have the same finite-height
;;; model as walls for LOS, while remaining excluded from jump feature lists.
;;;
;;; Endpoint coordinates come from two relations, split by ownership: LOCATION-COORDS>
;;; (nested from -location-coordinates, shared with walkability.lisp's own coordinate
;;; substrate, so a location's position is entered once even when a problem uses both
;;; capabilities) for location endpoints, and APPARATUS-COORDS> (declared here) for
;;; transmitter/receiver/repeater/gun functional points -- a problem with pure location-to-location
;;; beams and no fixtures never needs APPARATUS-COORDS> at all.  A gun's sightlines are
;;; derived the same way a receiver's are, gated on a jammer being present -- as the
;;; gate sightlines are, since nothing but jam-target ever reads either.
;;;
;;; DERIVE-LOS-FROM-SEGMENTS tests every location<->apparatus, location<->gate, and
;;; location<->location pair against that geometry, recording every finite barrier crossing
;;; and every gate that properly intersects as an occluder.  A wall crossing counts at its own corner
;;; exactly like its interior -- so a sightline can't leak through the junction where it
;;; meets another wall, a gate, or the boundary wall -- while a gate stays strict at its own
;;; corner, since the neighboring wall already covers that point; a beam endpoint that lies
;;; exactly on a wall or gate, corner or interior, is an authoring error (see BEAM-
;;; COORDINATES-OBSTACLE-INTERSECTION-PARAMETER).  A gate has no APPARATUS-COORDS> of its
;;; own -- it is authored as an extended segment, not a point endpoint -- and any visible
;;; part of it can be jammed (told by D, 2026-12-09), so a location's view of a gate is not
;;; one LOS-VIA sightline but a GATE-SIGHTLINES> fact: the barriers crossed by a line to each
;;; of several points along the gate, one to every *GATE-AIM-SPACING*.  When the
;;; problem also asserts BOUNDARY-WALL -- a closed polygon whose final point explicitly
;;; repeats its first -- each consecutive polygon edge contributes its own retained crossing.
;;; -walkability-coordinates.lisp's walking traverse-via derivation folds BOUNDARY-WALL in the same way
;;; (as a solid boundary segment, alongside WALL-SEGMENT>), so a problem that asserts it gets
;;; ordinary LOS and walkability remain blocked at the map's edge automatically, while a
;;; sufficiently elevated beam or jammer sightline can clear its default height 6.
;;;
;;; The location<->apparatus and location<->location branches additionally test every other
;;; location as a candidate occluder: BEAM-COORDINATES-LOCATION-OCCLUDES-BEAM projects the
;;; candidate onto the beam's line and accepts it iff that projection falls strictly between
;;; the beam's own two endpoints (a location never occludes a beam it terminates) and its
;;; perpendicular distance from the line is within *BEAM-OCCLUSION-TOLERANCE* (default 1/2,
;;; a half-unit radius; a problem may override it with DEFPARAMETER after including its
;;; parent technology).  A
;;; qualifying location is appended to the occluder list as a bare location name, exactly like
;;; a qualifying gate; distances are compared squared throughout to stay in exact rational
;;; arithmetic.  The location<->gate and location<->gun branches deliberately
;;; do not gain this test -- nothing but jam-target ever reads either, and a jammer's line to
;;; its target is not blocked by intervening objects, by design.
;;;
;;; Declares LOS-ENDPOINT itself, as (either transmitter receiver floor-repeater
;;; wall-repeater gun location) -- the composite every consuming query/init-action here
;;; iterates over.  A problem may also declare it identically in its own DEFINE-TYPES (as
;;; problem-corner-topo does); CHECK-TYPE-SIGNATURE-CONSISTENCY requires every declaration
;;; to resolve to the same instance list, so the duplicate is harmless.
;;;
;;; Self-contained; spliced by (include-tech -beam-los-coordinates), nested from visibility
;;; and from -beam-crossing-coordinates (itself nested from beam-crossing).  Splicing is
;;; deduplicated per problem copy, so a problem including both visibility and beam-crossing
;;; still gets this file exactly once, and always before -beam-crossing-coordinates' own
;;; ESTABLISH-BEAM-COORDINATES/DERIVE-BEAM-CROSSINGS-BEFORE-GATE, regardless of which of the two
;;; parent techs the problem lists first.
;;;
;;; REQUIRES:
;;;   types     : location  --  declared by the problem; transmitter, receiver, repeater, gun
;;;               declared optional by -visibility/-beam-substrate, sibling nested
;;;               includes of the parent techs
;;;   relations : los-via, los-barrier-crossings>, gate-sightlines>  --  declared by
;;;               visibility.lisp, this file's primary parent; a beam-crossing problem
;;;               reaching this file through -beam-crossing-coordinates must still include
;;;               visibility for these relations to exist
;;; PROVIDES:
;;;   nested    : -location-coordinates (LOCATION-COORDS>; shared with walkability, so
;;;               a location's coordinates are entered once regardless of which
;;;               capabilities the problem uses)
;;;   parameter : *beam-occlusion-tolerance*, default 1/2 -- a technology-owned geometric
;;;               tolerance; a problem may override it with DEFPARAMETER after inclusion.
;;;               *gate-aim-spacing*, default 1/2 -- how closely points along a gate are tried
;;;               when asking whether any part of it is in sight, and how much must show
;;;   types     : los-endpoint (either transmitter receiver floor-repeater wall-repeater
;;;               gun location);
;;;               jammer and gun
;;;               declared optional here only to gate DERIVE-LOS-FROM-SEGMENTS's
;;;               gate and gun derivations below, so a problem with
;;;               no jammer never gets location<->gate or location<->gun sightlines
;;;               nothing can consume
;;;   nested    : -apparatus-coordinates (apparatus-coords>, formerly declared here);
;;;               -segment-geometry (segment relations, boundary height, and validation)
;;;   relations : wall-segment>, edge-segment>, gate-segment>, boundary-wall -- all default
;;;               to no facts; a problem that asserts wall-segment>, edge-segment>, or
;;;               boundary-wall gets
;;;               LOS-VIA derived automatically
;;;               instead of hand-authoring them; boundary-wall additionally folds its
;;;               polygon edges into that derivation's finite-barrier crossings
;;;   functions : beam-coordinates-coupled-beams -- stable raw enumeration shared with
;;;               beam-direct and -beam-crossing-coordinates
;;;   queries   : beam-coordinates-endpoint-xy, beam-coordinates-elevation-at -- live
;;;               (query-time, not just init-time) coordinate lookup and interpolation,
;;;               read by visibility.lisp's beam-visible; consulted for a hand-authored
;;;               location occluder exactly as for a derived one, so a problem that hand-
;;;               authors LOS-VIA directly (bypassing WALL-SEGMENT>
;;;               derivation) can still list a location as an occluder.  A sloped beam needs
;;;               LOCATION-COORDS>/APPARATUS-COORDS> asserted for that location and both
;;;               endpoints even though DERIVE-LOS-FROM-SEGMENTS itself never runs; a
;;;               horizontal beam needs none.  BEAM-COORDINATES-ENDPOINT-XY errors by name
;;;               if a coordinate needed for interpolation is missing
;;;   init      : derive-los-from-segments

(include-tech -location-coordinates)
(include-tech -apparatus-coordinates)
(include-tech -segment-geometry)

(in-package :ww)


(defparameter *beam-occlusion-tolerance* 1/2
  "Maximum perpendicular distance from a beam line at which a location can occlude it.")


(defparameter *gate-aim-spacing* 1/2
  "Spacing of the points along a gate tried when asking whether any part of it is in sight,
   and the least height of it that must show there.  Anything smaller can come from where a
   diagram happens to draw its lines, and is not counted.")


(define-optional-types jammer gun floor-repeater wall-repeater)


(defun beam-coordinates-coupled-beams ()
  ;; Fixed directional beams authored through COUPLED.  Read *STATIC-DB* directly so this
  ;; geometry helper remains usable whether or not the calling technology has a translated
  ;; query over COUPLED.  Stable endpoint ordering keeps every downstream crossing identity
  ;; reproducible across runs.
  (let ((pairs (loop for key being the hash-keys of *static-db*
                     when (and (consp key) (eq (first key) 'coupled))
                       collect (list (second key) (third key)))))
    (sort pairs (lambda (left right)
                  (if (string= (symbol-name (first left)) (symbol-name (first right)))
                    (string< (symbol-name (second left)) (symbol-name (second right)))
                    (string< (symbol-name (first left)) (symbol-name (first right))))))))


(define-types
  repeater (either floor-repeater wall-repeater)
  los-endpoint
    (either transmitter receiver floor-repeater wall-repeater gun location))


;;;; GEOMETRY HELPERS ;;;;
;;;; Plain Lisp functions operating on positions/beams passed as arguments -- no live
;;;; database access, so no WW query wrapper is needed for these.


(defun beam-coordinates-position (endpoint positions)
  (or (rest (assoc endpoint positions))
      (error "No position is defined for beam endpoint ~A." endpoint)))


(defun beam-coordinates-gate-aim-points (gate-record)
  "Points (x y) spread evenly along a gate's span, one to every *GATE-AIM-SPACING*, where a
   jam line may reach it.  Each lies mid-way along its own stretch, so never on a gate post."
  (destructuring-bind (x1 y1 x2 y2) (rest gate-record)
    (let* ((span (+ (abs (- x2 x1)) (abs (- y2 y1))))  ;segments are axis-aligned
           (count (max 1 (floor span *gate-aim-spacing*))))
      (loop for index from 0 below count
            for along = (/ (+ index 1/2) count)
            collect (list (+ x1 (* along (- x2 x1)))
                          (+ y1 (* along (- y2 y1))))))))


(defun beam-coordinates-gate-sightlines
    (location gate-record positions walls edges boundary-segments gates)
  "The barrier crossings of the lines from LOCATION to the aim points on the gate, as a list
   of crossing lists, shortest first.  Just (NIL) when some line crosses nothing, since that
   part of the gate is then always in sight.  A stretch of the gate behind the same barriers
   throughout keeps only the lines to its two ends, where the most shows over or under them."
  (let* ((gate (first gate-record))
         (sightlines
           (loop for point in (beam-coordinates-gate-aim-points gate-record)
                 collect (beam-coordinates-barrier-crossings
                           (list location gate) (acons gate point positions)
                           walls edges boundary-segments gates)))
         (barrier-lists
           (loop for crossings in sightlines
                 collect (mapcar #'second crossings))))
    (if (member nil sightlines)
      (list nil)
      (sort (loop for crossings in sightlines
                  for barriers in barrier-lists
                  for previous in (cons :none barrier-lists)
                  for next in (append (rest barrier-lists) '(:none))
                  unless (and (equal barriers previous)
                              (equal barriers next))
                    collect crossings)
            #'< :key #'length))))


(defun beam-coordinates-boundary-segments (boundary-points)
  ;; Converts an explicitly closed BOUNDARY-WALL point list into wall-shaped
  ;; (name x1 y1 x2 y2) records, one per consecutive polygon edge.  Fed into
  ;; DERIVE-LOS-FROM-SEGMENTS below as finite barriers alongside WALL-SEGMENT>.  A plain
  ;; edge index provides stable identity within this one boundary polygon.
  (loop for (point1 point2) on boundary-points
        while point2
        for edge-index from 1
        collect (list edge-index
                      (first point1) (second point1)
                      (first point2) (second point2))))


(defun beam-coordinates-segment-intersection-parameters (x1 y1 x2 y2 x3 y3 x4 y4)
  "The point where the infinite lines through (X1 Y1)-(X2 Y2) and (X3 Y3)-(X4 Y4) meet,
   returned as two parameters: the first measured along the first segment, the second along
   the second.  NIL when the two are parallel or collinear, the only case with no single
   meeting point.  Every value is an exact rational, so a caller's containment tests are
   exact too.

   Deliberately says nothing about whether that point lies *within* either segment.  Its two
   callers disagree about exactly that, and about what an endpoint landing on the other
   segment means, which is the part that belongs to them:
   BEAM-COORDINATES-OBSTACLE-INTERSECTION-PARAMETER treats a beam endpoint on an obstacle as
   an authoring error and lets a wall's own endpoint block, while
   -beam-crossing-coordinates' BEAM-COORDINATES-PROPER-INTERSECTION-PARAMETERS wants a
   strict interior crossing on both sides and rejects beams sharing an endpoint outright."
  (let* ((dx1 (- x2 x1))
         (dy1 (- y2 y1))
         (dx2 (- x4 x3))
         (dy2 (- y4 y3))
         (offset-x (- x3 x1))
         (offset-y (- y3 y1))
         (denominator (- (* dx1 dy2) (* dy1 dx2))))
    (unless (zerop denominator)
      (values (/ (- (* offset-x dy2) (* offset-y dx2)) denominator)
              (/ (- (* offset-x dy1) (* offset-y dx1)) denominator)))))


(defun beam-coordinates-obstacle-intersection-parameter (beam positions obstacle &optional endpoints-block)
  ;; Returns BEAM's own parameter (0 < t < 1) where OBSTACLE -- an (name x1 y1 x2 y2)
  ;; wall, edge, gate, or boundary segment record -- crosses BEAM's interior, or nil if it
  ;; doesn't.  Strict on BEAM's own side always: BEAM's own
  ;; endpoint touching OBSTACLE is never itself a crossing (see the error clause below
  ;; instead).  On OBSTACLE's side, ENDPOINTS-BLOCK controls whether OBSTACLE's own
  ;; endpoint also counts: nil (the default; gates use this) keeps the strict reading,
  ;; since a gate's own corner is already covered by its neighboring wall's inclusive
  ;; endpoint, so leaving gates strict avoids a redundant conditional occluder there;
  ;; true (walls, and BOUNDARY-WALL edges folded in as walls) also blocks at OBSTACLE's
  ;; own endpoint, so a beam threading exactly through the corner where two walls (or a
  ;; wall and the boundary wall) meet can't slip through for want of either wall's
  ;; interior, read strictly, containing that point.
  ;;
  ;; Errors if BEAM's own endpoint -- a location or fixture's authored position -- lies
  ;; exactly on OBSTACLE's own segment, corner or interior: a fixture must always be
  ;; offset off every segment barrier it sits beside, never placed on one, so this is an
  ;; authoring mistake to catch, not a case to silently resolve either way.
  (let ((position1 (beam-coordinates-position (first beam) positions))
        (position2 (beam-coordinates-position (second beam) positions)))
    (multiple-value-bind (parameter1 parameter2)
        (beam-coordinates-segment-intersection-parameters
          (first position1) (second position1)
          (first position2) (second position2)
          (second obstacle) (third obstacle)
          (fourth obstacle) (fifth obstacle))
      (when parameter1
        (when (and (<= 0 parameter2 1) (or (zerop parameter1) (= parameter1 1)))
          (error "Beam endpoint ~A lies exactly on obstacle ~A; offset the fixture or ~
                  location off the barrier segment instead of leaving it on one."
                 (if (zerop parameter1) (first beam) (second beam))
                 (first obstacle)))
        (when (and (< 0 parameter1 1)
                   (if endpoints-block (<= 0 parameter2 1) (< 0 parameter2 1)))
          parameter1)))))


(defun beam-coordinates-barrier-crossing-records
    (beam positions obstacles kind endpoints-block)
  ;; One stable record per 2D crossing: (kind identity beam-parameter x1 y1 x2 y2).
  ;; BEAM is oriented exactly like LOS-BARRIER-CROSSINGS>, so the stored parameter can be
  ;; applied directly to the caller's near and far elevations at runtime.
  (loop for obstacle in obstacles
        for endpoint-gate = (and (eql kind :gate)
                                 (member (first obstacle) beam :test #'eql))
        for parameter = (unless endpoint-gate
                          (beam-coordinates-obstacle-intersection-parameter
                            beam positions obstacle endpoints-block))
          when parameter
            collect (list kind (first obstacle) parameter
                          (second obstacle) (third obstacle)
                          (fourth obstacle) (fifth obstacle))))


(defun beam-coordinates-barrier-crossings
    (beam positions walls edges boundary-segments gates)
  ;; Retains every crossing rather than deleting the whole 2D sightline.  Wall, edge, and
  ;; boundary endpoints count as crossings; gate endpoints remain strict because their
  ;; neighboring solid segment owns the shared corner.
  (append
    (beam-coordinates-barrier-crossing-records beam positions walls :wall t)
    (beam-coordinates-barrier-crossing-records beam positions edges :edge t)
    (beam-coordinates-barrier-crossing-records
      beam positions boundary-segments :boundary t)
    (beam-coordinates-barrier-crossing-records beam positions gates :gate nil)))


(defun beam-coordinates-gate-occluders (crossings)
  (loop for crossing in crossings
        when (eql (first crossing) :gate)
          collect (second crossing)))


(defun beam-coordinates-reverse-crossings (crossings)
  ;; Used for the reverse direction of a symmetric location sightline.  Geometry and
  ;; identity remain unchanged; only the oriented beam parameter changes.
  (mapcar (lambda (crossing)
            (list (first crossing) (second crossing) (- 1 (third crossing))
                  (fourth crossing) (fifth crossing)
                  (sixth crossing) (seventh crossing)))
          crossings))


(defun beam-coordinates-location-occluders (beam positions locations tolerance)
  ;; Every other location whose position lies within TOLERANCE of BEAM's interior --
  ;; strictly between its two endpoints.  A location that is itself one of BEAM's own two
  ;; endpoints is skipped outright, the same way BEAM-COORDINATES-LOS-OCCLUDERS skips a
  ;; gate against a beam it is itself an endpoint of.
  (loop for location in locations
        unless (member location beam :test #'eql)
          append (when (beam-coordinates-location-occludes-beam
                         beam positions (beam-coordinates-position location positions)
                         tolerance)
                   (list location))))


(defun beam-coordinates-projection-parameter (x1 y1 x2 y2 x3 y3)
  ;; (x3,y3)'s own orthogonal projection parameter onto the line from (x1,y1) to (x2,y2) --
  ;; 0 at the first point, 1 at the second.  Shared by the init-time occlusion test
  ;; (BEAM-COORDINATES-LOCATION-OCCLUDES-BEAM, below) and the live elevation interpolation a
  ;; beam or sightline consumer performs at query time (BEAM-COORDINATES-ELEVATION-AT).
  (let ((dx (- x2 x1))
        (dy (- y2 y1)))
    (/ (+ (* (- x3 x1) dx) (* (- y3 y1) dy)) (+ (* dx dx) (* dy dy)))))


(defun beam-coordinates-location-occludes-beam (beam positions location-position tolerance)
  ;; True iff LOCATION-POSITION's own orthogonal projection onto BEAM's line falls strictly
  ;; between BEAM's two endpoints and its perpendicular distance from that line is within
  ;; TOLERANCE -- strict at BEAM's own endpoints exactly like BEAM-COORDINATES-OBSTACLE-
  ;; INTERSECTION-PARAMETER's own segment-barrier test: a location standing at (or beyond) either
  ;; endpoint is never its own occluder.  Coincident 2D endpoints have no interior horizontal
  ;; segment, so no location can occlude between them; this occurs legitimately when two
  ;; locations represent different elevations at the same map coordinates.  Compares squared
  ;; distances throughout to stay in exact rational arithmetic.
  (let* ((position1 (beam-coordinates-position (first beam) positions))
         (position2 (beam-coordinates-position (second beam) positions))
         (x1 (first position1))
         (y1 (second position1))
         (x2 (first position2))
         (y2 (second position2))
         (x3 (first location-position))
         (y3 (second location-position)))
    (unless (and (= x1 x2) (= y1 y2))
      (let ((parameter
              (beam-coordinates-projection-parameter x1 y1 x2 y2 x3 y3)))
        (and (< 0 parameter 1)
             (let* ((nearest-x (+ x1 (* parameter (- x2 x1))))
                    (nearest-y (+ y1 (* parameter (- y2 y1))))
                    (offset-x (- x3 nearest-x))
                    (offset-y (- y3 nearest-y))
                    (distance-squared (+ (* offset-x offset-x) (* offset-y offset-y))))
               (<= distance-squared (* tolerance tolerance))))))))


;;;; QUERY FUNCTIONS ;;;;


(define-query beam-coordinates-endpoint-positions ()
  ;; Routes each los-endpoint to its owning position relation: LOCATION-COORDS> for a
  ;; location, APPARATUS-COORDS> (transmitter/receiver/repeater/gun) for everything else.
  (do (assign $positions nil)
      (doall (?endpoint los-endpoint)
        (if (location ?endpoint)
          (if (bind (location-coords> ?endpoint $x $y))
            (push (list ?endpoint $x $y) $positions)
            (error "No LOCATION-COORDS> is defined for location ~A." ?endpoint))
          (if (bind (apparatus-coords> ?endpoint $x $y))
            (push (list ?endpoint $x $y) $positions)
            (error "No APPARATUS-COORDS> is defined for beam endpoint ~A." ?endpoint))))
      $positions))


(define-query beam-coordinates-endpoint-xy (?endpoint los-endpoint)
  ;; ?endpoint's own live coordinates, routed the same way BEAM-COORDINATES-ENDPOINT-
  ;; POSITIONS routes them at init time: LOCATION-COORDS> for a location, APPARATUS-COORDS>
  ;; for a non-location beam endpoint.  Errors by name if the fact is missing, exactly like
  ;; that init-time sibling -- a bare BIND left unguarded here would instead leave $x/$y nil
  ;; and only fail later, confusingly, inside BEAM-COORDINATES-PROJECTION-PARAMETER's
  ;; arithmetic.  When called for a sloped hand-authored beam, the location occluder needs
  ;; coordinates for itself and both endpoints, not just for the LOS pair the fact names.
  (if (location ?endpoint)
    (do (or (bind (location-coords> ?endpoint $x $y))
            (error "No LOCATION-COORDS> is defined for location ~A." ?endpoint))
        (values $x $y))
    (do (or (bind (apparatus-coords> ?endpoint $x $y))
            (error "No APPARATUS-COORDS> is defined for beam endpoint ~A." ?endpoint))
        (values $x $y))))


(define-query beam-coordinates-elevation-at
    (?occluder location
     ?from los-endpoint
     ?near-elevation
     ?to los-endpoint
     ?far-elevation)
  ;; The occluder and endpoints are Wouldwork objects. Elevations are computed Lisp values
  ;; and therefore deliberately have no Wouldwork object type.
  ;;
  ;; The beam's own interpolated elevation at ?occluder's position along the line from ?from
  ;; to ?to -- linear between ?near-elevation (at ?from) and ?far-elevation (at ?to), weighted
  ;; by ?occluder's own live projection parameter on that line.  Read by visibility.lisp's
  ;; beam-visible for a location occluder it has already confirmed qualifies.
  (do (mv-assign ($x1 $y1) (beam-coordinates-endpoint-xy ?from))
      (mv-assign ($x2 $y2) (beam-coordinates-endpoint-xy ?to))
      (mv-assign ($x3 $y3) (beam-coordinates-endpoint-xy ?occluder))
      (assign $parameter (beam-coordinates-projection-parameter $x1 $y1 $x2 $y2 $x3 $y3))
      (+ ?near-elevation (* $parameter (- ?far-elevation ?near-elevation)))))


;;;; INITIALIZATION ;;;;


(define-init-action derive-los-from-segments
  ;; Derives every LOS-VIA sightline -- to apparatus, to another location, and, when a
  ;; jammer is present, to a gate or gun -- from wall/edge/gate/boundary raw segment
  ;; geometry, when the problem supplies it, instead of requiring them hand-authored.
  ;; The gate and gun sightlines are both gated on (exists (?j
  ;; jammer) t): nothing but jam-target ever consumes a location<->gate or location<->gun
  ;; sightline, so a problem without a jammer (like corner-topo) skips both derivations
  ;; entirely rather than asserting facts no query ever reads.  A gate gets
  ;; GATE-SIGHTLINES> in place of LOS-VIA, since it is authored as an extended segment
  ;; rather than a point endpoint.  When the problem also asserts BOUNDARY-WALL, each polygon edge
  ;; (BEAM-COORDINATES-BOUNDARY-SEGMENTS) is retained alongside internal wall, edge, and gate
  ;; crossings.  Ordinary sight treats solid crossings as opaque; beam and elevated-jammer
  ;; sight evaluates their vertical span at runtime.  This init-action runs before the
  ;; problem's own INITIALIZE-
  ;; DERIVED-STATE calls PROPAGATE-CHANGES!.  Runs only when the problem has asserted
  ;; WALL-SEGMENT>, EDGE-SEGMENT>, or BOUNDARY-WALL -- inert otherwise, so a problem that hand-authors its
  ;; own LOS facts instead is unaffected.  Defined here, textually before
  ;; -beam-crossing-coordinates' own ESTABLISH-BEAM-COORDINATES when that file is also
  ;; spliced: init-actions run in file/load order (see that init-action's own commentary
  ;; there on DO-INIT-ACTION-UPDATES), not by the numeric-looking argument below, and
  ;; ESTABLISH-BEAM-COORDINATES reads LOS-VIA to enumerate its own
  ;; beam set.  Ends with its own CONVERT-DATABASES-TO-INTEGERS for the same reason that
  ;; init-action does -- so the facts asserted here are visible to its own later BIND calls.
  ;;
  ;; The location<->apparatus and location<->location branches additionally append every
  ;; other location that occludes the beam within *BEAM-OCCLUSION-TOLERANCE* (default 0,
  ;; exact collinearity); the location<->gate and location<->gun branches deliberately do
  ;; not, since only jam-target ever reads those two, and a jammer's line to its target is
  ;; not blocked by intervening objects.
  0
  ()
  (or (exists (?wall wall)
        (bind (wall-segment> ?wall $x1 $y1 $x2 $y2 $z)))
      (exists (?edge edge)
        (bind (edge-segment> ?edge $x1 $y1 $x2 $y2 $z)))
      (bind (boundary-wall $some-boundary-points)))
  ()
  (assert
    (do (assign $walls (wall-segment-records))
        (assign $edges (edge-segment-records))
        (assign $gates (gate-segment-records))
        (assign $boundary-segments
                (if (bind (boundary-wall $boundary-points))
                  (beam-coordinates-boundary-segments $boundary-points)))
        (assign $positions (beam-coordinates-endpoint-positions))
        (assign $locations (gethash 'location *types*))
        (doall (?location location)
          (doall (?transmitter transmitter)
            (do (assign $beam (list ?location ?transmitter))
                (assign $crossings
                        (beam-coordinates-barrier-crossings
                          $beam $positions $walls $edges $boundary-segments $gates))
                (assign $location-occluders
                        (beam-coordinates-location-occluders
                          $beam $positions $locations *beam-occlusion-tolerance*))
                (los-via ?location
                                  (append (beam-coordinates-gate-occluders $crossings)
                                          $location-occluders)
                                  ?transmitter)
                (los-barrier-crossings> ?location $crossings ?transmitter))))
        (doall (?location location)
          (doall (?receiver receiver)
            (do (assign $beam (list ?location ?receiver))
                (assign $crossings
                        (beam-coordinates-barrier-crossings
                          $beam $positions $walls $edges $boundary-segments $gates))
                (assign $location-occluders
                        (beam-coordinates-location-occluders
                          $beam $positions $locations *beam-occlusion-tolerance*))
                (los-via ?location
                                  (append (beam-coordinates-gate-occluders $crossings)
                                          $location-occluders)
                                  ?receiver)
                (los-barrier-crossings> ?location $crossings ?receiver))))
        (doall (?location location)
          (doall (?repeater repeater)
            (do (assign $beam (list ?location ?repeater))
                (assign $crossings
                        (beam-coordinates-barrier-crossings
                          $beam $positions $walls $edges $boundary-segments $gates))
                (assign $location-occluders
                        (beam-coordinates-location-occluders
                          $beam $positions $locations *beam-occlusion-tolerance*))
                (los-via ?location
                                  (append (beam-coordinates-gate-occluders $crossings)
                                          $location-occluders)
                                  ?repeater)
                (los-barrier-crossings> ?location $crossings ?repeater))))
        (if (exists (?j jammer) t)
          (do (doall (?location location)
                (doall (?gate gate)
                  (if (assoc ?gate $gates)
                    (do (assign $sightlines
                                (beam-coordinates-gate-sightlines
                                  ?location (assoc ?gate $gates) $positions $walls $edges
                                  $boundary-segments $gates))
                        (gate-sightlines> ?location $sightlines ?gate)))))
              (doall (?location location)
                (doall (?gun gun)
                  (do (assign $beam (list ?location ?gun))
                      (assign $crossings
                              (beam-coordinates-barrier-crossings
                                $beam $positions $walls $edges $boundary-segments $gates))
                      (los-via ?location
                                        (beam-coordinates-gate-occluders $crossings)
                                        ?gun)
                      (los-barrier-crossings> ?location $crossings ?gun))))))
        (doall (?source location)
          (doall (?destination location)
            (if (member ?destination
                        (rest (member ?source (gethash 'location *types*))))
              (do (assign $beam (list ?source ?destination))
                  (assign $crossings
                          (beam-coordinates-barrier-crossings
                            $beam $positions $walls $edges $boundary-segments $gates))
                  (assign $location-occluders
                          (beam-coordinates-location-occluders
                            $beam $positions $locations *beam-occlusion-tolerance*))
                  (los-via ?source
                                   (append (beam-coordinates-gate-occluders $crossings)
                                           $location-occluders)
                                   ?destination)
                  (los-barrier-crossings> ?source $crossings ?destination)
                  (los-barrier-crossings>
                    ?destination
                    (beam-coordinates-reverse-crossings $crossings)
                    ?source)))))
        (convert-databases-to-integers))))
