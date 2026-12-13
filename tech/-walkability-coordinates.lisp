;;; Filename: -walkability-coordinates.lisp

;;; Walkability coordinates substrate: derives the walk-kind traversal facts (and, for
;;; rides into an air stream's destination, their directed form) from raw segment
;;; geometry, for a problem that
;;; would rather author 2D positions than hand-list which locations can walk to which.
;;; Nested under public walkability and under -stream-passability; entirely inert unless
;;; the problem actually asserts WALL-SEGMENT>, EDGE-SEGMENT>, or BOUNDARY-WALL -- a
;;; problem that hand-authors its walking facts directly is unaffected.  Edge segments block
;;; walking exactly like wall segments -- both feed the same solids list below.  LOS gives
;;; edges finite height; walking stays elevation-blind here, and an authored clause naming
;;; an edge is a jump across it.
;;;
;;; Walking connectivity is a region-adjacency question.  Every wall/gate/window/screen
;;; segment and boundary edge is axis-aligned (a diagonal one is an authoring mistake,
;;; caught during initialization validation; the derivation also checks its own
;;; invariant).  The segments' own coordinates induce a coordinate-compressed
;;; arrangement: a grid of cells whose edge-intervals are each classified from the
;;; segments covering them -- solid (wall/window/boundary), one conjunctive hard-door
;;; clause (one or more co-located gates/screens), one stream curtain, or open.  A stream
;;; curtain cannot share an interval with another door because its directional ride
;;; semantics are not an ordinary conjunction.  A gate/screen whose vertical span
;;; intersects a coincident solid is likewise an authoring contradiction and error.  Cells
;;; united across open intervals form zones; door intervals between distinct zones form
;;; a labeled zone graph.  A door may share an XY interval with a wall or edge only when
;;; the solid's top is at or below the door's base: that is a supported elevated doorway,
;;; not a doorway cut through the solid.  Its planar interval remains solid for this
;;; single-layer walking arrangement; an authored jump, climb, or stairway handles access
;;; at the upper level.  Every genuine vertical overlap remains an authoring error.
;;; For every zone pair, a fixpoint over antichains of door-sets
;;; computes ALL subset-minimal door-sets -- each a set of doors sufficient for some
;;; physical route -- and a location pair's traverse-via value is that family in DNF: ()
;;; still means direct/unguarded, and a nonempty value is a list of clauses, OR over
;;; clauses, AND within (matching the CONTROLS convention).  Families are emitted in
;;; canonical order (doors within a clause by name; clauses by length then
;;; lexicographically) so derived facts are deterministic and diffable.
;;;
;;; A wall-mounted fan's air stream is DERIVED geometry, not authored: its center line
;;; runs from the gears' HAS-POSITION location (the swept location) to the AIMED-AT
;;; destination (error unless axis-aligned), extended backward behind the fan to the
;;; nearest solid (the backstop -- the wall the gears hang on), and widened to the
;;; stream's width -- 3 units by default, overridable per gears with a STREAM-WIDTH
;;; fact (see -stream-passability.lisp, which owns that relation and redefines
;;; WALKABILITY-COORDINATES-STREAM-SPECS to gather the facts; the default here
;;; returns none, so walkability alone never references blower relations).  The
;;; resulting band is a conditional barrier region: its perimeter -- the front edge at
;;; the destination and the two sides, never the backstop edge -- enters the
;;; arrangement as curtain intervals labeled with the GEARS name (passable only while
;;; no blowing fan is mounted -- see -stream-passability's OBSTACLE-CLEAR extension),
;;; clipped silently wherever a solid already covers them.  Crossing the band anywhere
;;; costs its gears once: two curtains on one route dedupe in the door-set algebra.
;;;
;;; A location on a stream curtain -- the AIMED-AT destination's normal situation,
;;; mid-interval on the front curtain -- belongs to the zone OUTSIDE the band only, and
;;; a location in the band's interior -- the swept location, or any other place in the
;;; stream, such as one in front of a gate or screen across it -- belongs to the band's
;;; own zone there only, so every walking edge to or from either spot's band side carries
;;; the gears in each clause automatically: the flowing stream is a wall, and its interior
;;; is standable exactly while it is off (Missing 7 of the technology review).  Each place
;;; in a band is recorded with IN-STREAM>, so the drive's sweep can strike what stands
;;; there.  Riding the stream is instead a property of the
;;; destination: from every zone flanking the band across a SIDE curtain, the
;;; destination's inbound direction additionally unions that zone's own family --
;;; while blowing, stepping laterally into the flow carries the walker to the
;;; destination; while off, the same trip is an ordinary walk across the dead band; so
;;; the edge free of the gears is correct in both regimes, and such pairs are emitted as
;;; directional traverse-via> facts (rides widen inbound, never outbound).  A gate or
;;; screen across the band between the entry and the destination stops the ride as it
;;; would the walk, so the ride's clause names it either way.  The front
;;; curtain grants no ride -- walking in against the flow is barred like any other
;;; gears-gated crossing.  A location inside two bands, on a covered solid interval,
;;; inside a gate/screen doorway, at a corner whose surrounding cells span several
;;; zones, or outside a declared boundary, errors.
;;; Location coordinates never induce grid lines -- they are points looked up in the
;;; arrangement afterward, so fractional authoring offsets need no grid alignment.
;;;
;;; The derivation is single-layer: after recognizing the supported-door exception above,
;;; segment coverage is elevation-blind and blocks every walking pair that crosses it
;;; regardless of level.  Multi-level maps therefore author an
;;; elevated platform's ground-level footprint as wall or edge segments (edge is the
;;; better fit -- it is precisely the vertical surface between two different-elevation
;;; regions), keep the platform's own locations inside that footprint, and connect the
;;; levels only with authored clauses naming the staircase, edge or ladder between them.
;;; The derivation emits nothing for a pair at different levels -- walking could never use
;;; it, including two distinct locations sharing the same x/y point, and a walk clause
;;; there would be read as a jump in a bare-level reading.  See problem-claustro-topo's
;;; slab (edge1/edge2) and problem-phobia-topo's location10/location11 pair for the
;;; patterns.
;;;
;;; A derived family for a pair that already has an authored fact in the same relation is
;;; unioned into that fact rather than asserted beside it: one fact per pair per relation.
;;; The union is kind-aware (see -traversal), so a derived () walk never absorbs an authored
;;; jump or stairs clause.
;;;
;;; Reuses LOCATION-COORDS> (nested from -location-coordinates, shared with
;;; visibility's -beam-los-coordinates substrate) for location coordinates.  Reuses the
;;; individually authored segment relations from nested -segment-geometry, shared with
;;; -beam-los-coordinates without requiring any beam tech.  SCREEN-SEGMENT> has no beam
;;; consumer, and streams none at
;;; all -- they affect walking only, never a sightline.
;;;
;;; The arrangement is kept after initialization in *WALKING-ARRANGEMENT*, read-only, for
;;; a consumer that must ask where a derived walk can go: stationary-mine's test of a walk
;;; past a mine (Missing 5 of the technology review).
;;;
;;; Self-contained; spliced by (include-tech -walkability-coordinates), nested from
;;; walkability and from -stream-passability.
;;;
;;; REQUIRES:
;;;   types     : location  --  declared by the problem, as walkability itself already
;;;               requires; screen declared optional by nested -passability, spliced by
;;;               walkability.lisp before this file
;;;   nested    : -traversal (traverse-via/traverse-via> and the DNF family algebra);
;;;               -location-coordinates (LOCATION-COORDS>); -vertical (BASE and TOP, to
;;;               recognize a door supported above a coincident wall/edge, and
;;;               LOCATION-ELEVATION, to skip pairs at different levels)
;;; PROVIDES:
;;;   relations : wall-segment>, edge-segment>, gate-segment>, window-segment>,
;;;               screen-segment>, boundary-wall  --  default to no facts; a problem
;;;               that asserts wall-segment>, edge-segment>, or boundary-wall gets its
;;;               walk-kind traversal facts derived automatically rather than authored;
;;;               (ride-via> location $list $list location)  --  derived: for a stream
;;;               destination ridden to from the source, the family that reaches it by
;;;               riding and the family that reaches it by walking alone, both raw --
;;;               (()) direct, NIL unreachable.  An agent riding in lands on a clear
;;;               flush support there (Differs 19; walkability, wall-blower);
;;;               (in-stream> location $symbol)  --  derived: a location strictly inside
;;;               the band of the named drive's stream, read by wall-blower's sweep
;;;   queries   : walkability-coordinates-stream-specs  --  default no streams;
;;;               redefined by -stream-passability where wall blowers exist;
;;;               walkability-coordinates-supported-door-solid-pairs -- vertical
;;;               support exceptions for otherwise contradictory planar overlaps;
;;;               terrain-complaints  --  default no complaints; redefined by
;;;               -terrain-consistency, which nests this file and -vertical, to
;;;               check the universal edge-span invariant against the arrangement below
;;;   variable  : *walking-arrangement*  --  the arrangement of the last derivation, NIL
;;;               for a problem that authors its walking by hand
;;;   init      : derive-walking-from-segments

(include-tech -traversal)
(include-tech -location-coordinates)
(include-tech -segment-geometry)
(include-tech -vertical)

(in-package :ww)


(define-static-relations
  (ride-via> location $list $list location)  ;derived; source, ride family, walk-alone family, stream destination
  (in-stream> location $symbol))  ;derived; a location inside the band of a wall drive's stream: the drive


(defparameter *walking-arrangement* nil
  "The arrangement DERIVE-WALKING-FROM-SEGMENTS built, kept for later read-only questions
   about where a walk can go.  DEFPARAMETER so it is NIL again for each staged problem, and
   stays so for one whose walking is authored by hand.")


;;;; DERIVATION CORE ;;;;
;;;; Plain Lisp functions operating on segments/positions passed as arguments -- no live
;;;; database access, so no WW query wrapper is needed for these.  High-level first.


(define-query walkability-coordinates-supported-door-solid-pairs ()
  ;; Pair every gate/screen with each wall/edge whose top does not enter the door's
  ;; vertical span.  Geometry filtering stays in the coverage classifier: carrying the
  ;; complete, usually tiny relation here keeps the planar segment records shared with
  ;; LOS unchanged.
  (do (assign $pairs nil)
      (doall (?door (either gate screen))
        (doall (?solid (either wall edge))
          (if (<= (top ?solid) (base ?door))
            (push (list ?door ?solid) $pairs))))
      $pairs))


(defun walkability-coordinates-build-arrangement
    (positions walls gates windows screens stream-specs boundary-points
     &optional supported-door-solid-pairs)
  ;; Computes the full walking arrangement once: solids, derived stream bands with their
  ;; curtain segments, coordinate-compressed cells, per-interval coverage
  ;; classification, flood-filled zones, the door-labeled zone graph, every location's
  ;; zone membership (with its ride zones, if it is a stream's destination), and the
  ;; minimal door-set family between every membership zone and every zone.  Returned as
  ;; a plist consumed pairwise by WALKABILITY-COORDINATES-PAIR-SPEC.
  (let* ((solids (append (mapcar (lambda (segment) (list :wall segment)) walls)
                         (mapcar (lambda (segment) (list :window segment)) windows)
                         (mapcar (lambda (segment) (list :boundary segment))
                                 (walkability-coordinates-boundary-segments boundary-points))))
         (bands (mapcar (lambda (spec)
                          (walkability-coordinates-stream-band
                            spec solids (append gates screens)))
                        stream-specs))
         (tagged (append solids
                         (mapcar (lambda (segment) (list :gate segment)) gates)
                         (mapcar (lambda (segment) (list :screen segment)) screens)
                         (loop for band in bands append (eighth band))))
         (xs (walkability-coordinates-axis-coordinates tagged :x))
         (ys (walkability-coordinates-axis-coordinates tagged :y))
         (coverage (walkability-coordinates-coverage-table tagged xs ys))
         (classified (walkability-coordinates-classify-coverage
                       coverage supported-door-solid-pairs))
         (zones (walkability-coordinates-flood-fill (length xs) (length ys) classified))
         (edges (walkability-coordinates-door-edges classified zones))
         (memberships (walkability-coordinates-memberships
                        positions xs ys classified zones boundary-points bands))
         (sources (remove-duplicates
                    (loop for (nil zone-list nil) in memberships append zone-list)))
         (families (walkability-coordinates-family-table edges sources)))
    ;; XS, YS, and ZONES are carried alongside the pairwise results so a consumer can
    ;; ask which zones flank a given segment interval, as -terrain-consistency does;
    ;; WALKABILITY-COORDINATES-PAIR-SPEC reads only the first two keys.  POSITIONS,
    ;; CLASSIFIED, and EDGES let stationary-mine retrace a walk's routes; BANDS give the
    ;; places in each stream.
    (list :memberships memberships :families families
          :xs xs :ys ys :zones zones
          :positions positions :classified classified :edges edges :bands bands)))


(defun walkability-coordinates-pair-spec (arrangement loc-a loc-b)
  ;; Resolves one location pair against the arrangement.  Returns NIL if no zone pair
  ;; across the two memberships is connected (blocked -- no fact), (:sym family) for an
  ;; ordinary symmetric traverse-via, or (:dir family-a->b family-b->a) when either endpoint
  ;; is a stream destination whose ride edges widen its inbound direction: the inbound
  ;; family additionally unions the source's families to the destination's ride zones
  ;; (riding the stream in from a side, or walking the same route while it is off), so
  ;; a ride can strictly widen inbound but never outbound.  A family of one empty
  ;; clause is normalized to NIL, the direct/unguarded value.
  (let* ((memberships (getf arrangement :memberships))
         (families (getf arrangement :families))
         (entry-a (assoc loc-a memberships))
         (entry-b (assoc loc-b memberships))
         (connected nil)
         (base nil))
    (dolist (za (second entry-a))
      (dolist (zb (second entry-b))
        (let ((fam (gethash (list za zb) families)))
          (when fam
            (setf connected t)
            (setf base (traversal-family-union base fam))))))
    (when connected
      (let ((into-b (walkability-coordinates-ride-augmented-family
                      base (walkability-coordinates-ride-family
                             (second entry-a) (third entry-b) families)))
            (into-a (walkability-coordinates-ride-augmented-family
                      base (walkability-coordinates-ride-family
                             (second entry-b) (third entry-a) families))))
        (if (equal into-a into-b)
          (list :sym (traversal-normalize-family into-a))
          (list :dir
                (traversal-normalize-family into-b)
                (traversal-normalize-family into-a)))))))


(defun walkability-coordinates-ride-augmented-family (base ride)
  ;; The inbound family into a location: BASE, widened by the RIDE family into it when it
  ;; is some stream's destination.
  (if ride
    (traversal-family-union base ride)
    base))


(defun walkability-coordinates-pair-ride (arrangement loc-a loc-b)
  ;; (ride base) when LOC-B is a stream's destination that can be ridden to from LOC-A:
  ;; RIDE the family that reaches it by riding, BASE the family that reaches it by walking
  ;; alone.  Both are raw families -- (()) direct, NIL unreachable -- so that RIDE-VIA>
  ;; keeps the two apart.  NIL when no ride reaches LOC-B from LOC-A.
  (let* ((memberships (getf arrangement :memberships))
         (families (getf arrangement :families))
         (entry-a (assoc loc-a memberships))
         (entry-b (assoc loc-b memberships))
         (ride (walkability-coordinates-ride-family
                 (second entry-a) (third entry-b) families))
         (base nil))
    (when ride
      (dolist (za (second entry-a))
        (dolist (zb (second entry-b))
          (let ((fam (gethash (list za zb) families)))
            (when fam
              (setf base (traversal-family-union base fam))))))
      (list ride base))))


(defun walkability-coordinates-ride-family (source-zones ride-zones families)
  ;; The family into a stream's destination by riding it: from every source zone to each of
  ;; its ride zones, each RIDE-ZONES entry a (zone . clause) -- reaching a zone flanking the
  ;; band's side curtains suffices, because stepping laterally into the blowing stream
  ;; carries the walker to the destination, and walking along the stopped band covers the
  ;; same trip while it is off.  Either way the trip crosses every gate or screen across the
  ;; band between that entry and the destination, so the entry's CLAUSE joins each route
  ;; (Differs 9 of the technology review).  NIL when no ride zone is reached.
  (let ((family nil))
    (dolist (source-zone source-zones)
      (dolist (ride ride-zones)
        (let ((fam (gethash (list source-zone (car ride)) families)))
          (when fam
            (setf family (traversal-family-union
                           family
                           (traversal-family-add-obstacles fam (cdr ride))))))))
    family))


(defun walkability-coordinates-stream-places (arrangement)
  ;; One (location drive) entry per location strictly inside a stream band of
  ;; ARRANGEMENT: the swept location, or any other place in the stream.  A location
  ;; inside two bands is an error, since the model cannot say which stream it is in.
  (loop for (location x y) in (getf arrangement :positions)
        for containing = (remove-if-not
                           (lambda (band)
                             (and (< (fourth band) x (fifth band))
                                  (< (sixth band) y (seventh band))))
                           (getf arrangement :bands))
        when (rest containing)
          do (error "Location ~A (~A ~A) lies inside the air stream bands of ~{~A~^ and ~}."
                    location x y (mapcar #'first containing))
        when containing
          collect (list location (first (first containing)))))


;;;; STREAM BANDS ;;;;
;;;; A band is (gears swept-location destination x-lo x-hi y-lo y-hi curtains
;;;; crossings): the stream's barred rectangle, its perimeter curtain segments, each
;;;; curtain a (:stream (gears x1 y1 x2 y2)) tagged segment, and the gates and screens
;;;; across it, each a (name . coordinate along the stream).  The front curtain (at the
;;;; destination) is always first in the curtain list; the two sides follow.


(defun walkability-coordinates-stream-band (spec solids doors)
  ;; SPEC is (gears swept-location destination sx sy dx dy width): the gears' own
  ;; position, the AIMED-AT destination and its position, and the stream's width.  The
  ;; center line must be axis-aligned; it extends backward from the swept location, away
  ;; from the destination, to the nearest solid (the backstop).  The band spans the
  ;; center line laterally by half the width each way; its curtains are the front edge
  ;; at the destination and the two sides -- the backstop edge is the solid itself, and
  ;; any gap beside the backstop is a real walkable slit, left open.
  (destructuring-bind (gears swept-location destination sx sy dx dy width) spec
    (when (and (= sx dx) (= sy dy))
      (error "The stream of ~A has coincident swept location and destination (~A ~A)."
             gears sx sy))
    (unless (or (= sy dy) (= sx dx))
      (error "The stream of ~A from (~A ~A) to (~A ~A) is not axis-aligned."
             gears sx sy dx dy))
    (if (= sy dy)
      (let* ((backstop (walkability-coordinates-stream-backstop
                         gears sx sy :vertical (> dx sx) solids))
             (x-lo (min backstop dx))
             (x-hi (max backstop dx))
             (y-lo (- sy (/ width 2)))
             (y-hi (+ sy (/ width 2))))
        (list gears swept-location destination x-lo x-hi y-lo y-hi
              (list (list :stream (list gears dx y-lo dx y-hi))
                    (list :stream (list gears x-lo y-lo x-hi y-lo))
                    (list :stream (list gears x-lo y-hi x-hi y-hi)))
              (walkability-coordinates-stream-crossings doors :vertical sy x-lo x-hi)))
      (let* ((backstop (walkability-coordinates-stream-backstop
                         gears sx sy :horizontal (> dy sy) solids))
             (y-lo (min backstop dy))
             (y-hi (max backstop dy))
             (x-lo (- sx (/ width 2)))
             (x-hi (+ sx (/ width 2))))
        (list gears swept-location destination x-lo x-hi y-lo y-hi
              (list (list :stream (list gears x-lo dy x-hi dy))
                    (list :stream (list gears x-lo y-lo x-lo y-hi))
                    (list :stream (list gears x-hi y-lo x-hi y-hi)))
              (walkability-coordinates-stream-crossings doors :horizontal sx y-lo y-hi))))))


(defun walkability-coordinates-stream-backstop (gears sx sy transversal-orientation destination-above-p solids)
  ;; The coordinate of the nearest solid crossing the stream's center line behind the
  ;; fan: among solids of TRANSVERSAL-ORIENTATION whose own extent contains the center
  ;; line's fixed coordinate, the closest one on the opposite side of the swept
  ;; position from the destination.
  (let ((along (if (eql transversal-orientation :vertical) sx sy))
        (fixed (if (eql transversal-orientation :vertical) sy sx))
        (best nil))
    (dolist (tagged-solid solids)
      (let ((segment (second tagged-solid)))
        (when (eql (walkability-coordinates-orientation segment) transversal-orientation)
          (let ((coordinate (if (eql transversal-orientation :vertical)
                              (second segment)
                              (third segment)))
                (range (walkability-coordinates-along-range segment transversal-orientation)))
            (when (and (<= (car range) fixed (cdr range))
                       (if destination-above-p (< coordinate along) (> coordinate along))
                       (or (null best)
                           (if destination-above-p (> coordinate best) (< coordinate best))))
              (setf best coordinate))))))
    (unless best
      (error "The stream of ~A has no solid backstop behind its fan at (~A ~A)."
             gears sx sy))
    best))


(defun walkability-coordinates-stream-crossings (doors orientation center lo hi)
  ;; Every gate or screen of DOORS, each (name x1 y1 x2 y2), lying across a stream's
  ;; center line strictly between the band's ends LO and HI, as (name . coordinate).
  ;; ORIENTATION is that of a crossing door, :vertical for a stream along x; CENTER is
  ;; the center line's fixed coordinate, a door's own endpoints counting as crossing it,
  ;; as in STREAM-FIRST-SEGMENT-CROSSED, which wall-blower reads.
  (loop for door in doors
        for coordinate = (if (eql orientation :vertical) (second door) (third door))
        for range = (walkability-coordinates-along-range door orientation)
        when (and (eql (walkability-coordinates-orientation door) orientation)
                  (< lo coordinate hi)
                  (<= (car range) center (cdr range)))
          collect (cons (first door) coordinate)))


(defun walkability-coordinates-along-range (segment orientation)
  ;; SEGMENT's own extent along its line's direction, as a sorted (low . high) pair: Y
  ;; for a :vertical segment, X for a :horizontal one.
  (let ((a (if (eql orientation :vertical) (third segment) (second segment)))
        (b (if (eql orientation :vertical) (fifth segment) (fourth segment))))
    (cons (min a b) (max a b))))


;;;; LOCATION MEMBERSHIP ;;;;


(defun walkability-coordinates-memberships (positions xs ys classified zones boundary-points bands)
  ;; One (location zone-list ride-zones) entry per location: the zones the location
  ;; belongs to, and -- when it is some stream's AIMED-AT destination -- the zones from
  ;; which that stream can be ridden to it (the zones across its band's side curtains),
  ;; each as (zone . clause), the clause naming the doors the ride crosses.
  ;; With a declared boundary, the unbounded corner cell's zone is the outside; a
  ;; location landing there is an authoring mistake caught here.
  (let ((outside (when boundary-points (aref zones 0 0))))
    (loop for (location x y) in positions
          collect (let ((zone-list (walkability-coordinates-resolve-location
                                     location x y xs ys classified zones bands))
                        (ride-zones (loop for band in bands
                                          when (eql location (third band))
                                            append (walkability-coordinates-band-side-zones
                                                     band xs ys classified zones))))
                    (when (and outside (member outside zone-list))
                      (error "Location ~A (~A ~A) lies outside the boundary wall."
                             location x y))
                    (list location zone-list (remove-duplicates ride-zones :test #'equal))))))


(defun walkability-coordinates-resolve-location (location x y xs ys classified zones bands)
  ;; A location's zone membership list: its cell's zone when strictly inside a cell, in
  ;; a stream band or not; either flanking cell's zone (they are one zone through that very interval) when on
  ;; an uncovered grid-line interval; the zone outside the band when on a stream-curtain
  ;; interval; the surrounding cells' shared zone when at a grid vertex -- counting only
  ;; the cells outside a stream band when the vertex lies on the band's edge, as on a
  ;; curtain interval (a stream's AIMED-AT end on a grid line, leap-of-faith's plate).
  ;; Inside a solid, inside a gate/screen doorway, or at a corner whose counted cells
  ;; disagree, errors -- an authoring mistake, not a case to guess at.
  (let ((xi (position x xs :test #'=))
        (yi (position y ys :test #'=))
        (col (walkability-coordinates-interval-index x xs))
        (row (walkability-coordinates-interval-index y ys)))
    (cond ((and (null xi) (null yi))
           ;; Inside a stream band the cell's zone is the band's own zone there, so every
           ;; walking edge to or from it carries the band's gears in each clause: it is
           ;; standable and enterable exactly while the stream is off (Missing 7).
           (list (aref zones col row)))
          ((null yi)
           (walkability-coordinates-resolve-on-line
             location x y :v (gethash (list :v xi row) classified)
             (aref zones xi row) (aref zones (1+ xi) row) bands))
          ((null xi)
           (walkability-coordinates-resolve-on-line
             location x y :h (gethash (list :h yi col) classified)
             (aref zones col yi) (aref zones col (1+ yi)) bands))
          (t
           (let* ((cells (list (list xi yi -1 -1) (list (1+ xi) yi 1 -1)
                               (list xi (1+ yi) -1 1) (list (1+ xi) (1+ yi) 1 1)))
                  (outside (remove-if (lambda (cell)
                                        (walkability-coordinates-quadrant-in-band-p
                                          x y (third cell) (fourth cell) bands))
                                      cells))
                  (corner-zones (remove-duplicates
                                  (mapcar (lambda (cell) (aref zones (first cell) (second cell)))
                                          (or outside cells)))))
             (when (rest corner-zones)
               (error "Location ~A (~A ~A) sits at a segment corner whose surrounding ~
                       cells span ~D zones; its zone is ambiguous."
                      location x y (length corner-zones)))
             corner-zones)))))


(defun walkability-coordinates-quadrant-in-band-p (x y dx dy bands)
  ;; True when the cell touching grid vertex (X, Y) on the DX, DY side (each -1 or 1) lies
  ;; inside some stream band.  A band's bounds are grid lines, so the cell lies wholly
  ;; inside the band or wholly outside it.
  (some (lambda (band)
          (and (if (minusp dx)
                 (and (< (fourth band) x) (<= x (fifth band)))
                 (and (<= (fourth band) x) (< x (fifth band))))
               (if (minusp dy)
                 (and (< (sixth band) y) (<= y (seventh band)))
                 (and (<= (sixth band) y) (< y (seventh band))))))
        bands))


(defun walkability-coordinates-resolve-on-line (location x y axis cover near-zone far-zone bands)
  ;; Membership for a location on a single grid-line interval of AXIS (:v or :h), given
  ;; that interval's classification and the two flanking cells' zones.  On a stream
  ;; curtain the location belongs to the zone OUTSIDE the band only -- the AIMED-AT
  ;; destination's normal situation, standing at the stream's mouth: the band side is
  ;; a place it could occupy only while the stream is off, reached by an ordinary
  ;; gears-gated crossing.  Every stream-curtain line coincides with one of its band's
  ;; four bounds, so comparing the line coordinate against the band rectangle picks the
  ;; outside flank.
  (cond ((null cover)
         (list near-zone))
        ((eql cover :solid)
         (error "Location ~A (~A ~A) lies inside a wall, window, or boundary segment."
                location x y))
        ((some (lambda (kind) (member kind '(:gate :screen))) (third cover))
         (error "Location ~A (~A ~A) lies inside doorway clause ~A."
                location x y (second cover)))
        (t  ;a stream curtain: the outside flank only
         (let ((band (find (first (second cover)) bands :key #'first)))
           (if (eql axis :v)
             (list (if (= x (fourth band)) near-zone far-zone))
             (list (if (= y (sixth band)) near-zone far-zone)))))))


(defun walkability-coordinates-band-side-zones (band xs ys classified zones)
  ;; Every zone lying just across one of BAND's unclipped SIDE curtain intervals -- the
  ;; zones a walker can ride BAND's stream from: stepping laterally into the flow
  ;; carries them to the destination.  Each is returned as (zone . clause), the clause
  ;; naming the gates and screens across the band between that interval and the
  ;; destination.  The front curtain (always first in the curtain list) never grants a
  ;; ride: entering against the flow is barred.
  (let ((neighbors nil))
    (dolist (curtain (rest (eighth band)))
      (dolist (key (walkability-coordinates-segment-interval-keys (second curtain) xs ys))
        (let ((class (gethash key classified)))
          (when (and (listp class)
                     (eql (first class) :door)
                     (member (first band) (second class)))
            (let ((clause (walkability-coordinates-ride-clause band key xs ys)))
              (destructuring-bind (axis line cross) key
                (if (eql axis :v)
                  (progn (push (cons (aref zones line cross) clause) neighbors)
                         (push (cons (aref zones (1+ line) cross) clause) neighbors))
                  (progn (push (cons (aref zones cross line) clause) neighbors)
                         (push (cons (aref zones cross (1+ line)) clause) neighbors)))))))))
    (remove-duplicates neighbors :test #'equal)))


(defun walkability-coordinates-ride-clause (band key xs ys)
  ;; The names of BAND's crossings between the side curtain interval KEY and the front
  ;; curtain: those the ride from that interval meets on its way.  A side interval of a
  ;; stream along x is a horizontal one, (:h line column), spanning XS; one along y is
  ;; vertical, (:v line row), spanning YS.  The front's coordinate along the stream is
  ;; read from the front curtain, first in the curtain list.
  (destructuring-bind (axis line cross) key
    (declare (ignore line))
    (let* ((coordinates (if (eql axis :h) xs ys))
           (lo (aref coordinates (1- cross)))
           (hi (aref coordinates cross))
           (front-segment (second (first (eighth band))))
           (front (if (eql axis :h) (second front-segment) (third front-segment))))
      (loop for (name . along) in (ninth band)
            when (if (> front hi) (>= along hi) (<= along lo))
              collect name))))


;;;; MINIMAL DOOR-SET FAMILIES ;;;;
;;;; A family is an antichain of door-sets: no clause a superset of another.  OR over
;;;; clauses, AND within -- the same DNF convention as CONTROLS.


(defun walkability-coordinates-family-table (edges sources)
  ;; For every source zone in SOURCES, relaxes families over the door-labeled zone graph
  ;; to a fixpoint: the source starts at the family of one empty clause; each edge
  ;; extends the near side's family by its conjunctive obstacle clause and merges into
  ;; the far side.  Families
  ;; only ever gain shorter/incomparable clauses, so the fixpoint terminates.  Returns a
  ;; hash of (source zone) -> family; a zone never reached from a source has no entry
  ;; (blocked).  A family exceeding 32 clauses signals a pathological door layout.
  (let ((table (make-hash-table :test 'equal)))
    (dolist (source sources)
      (let ((fams (make-hash-table)))
        (setf (gethash source fams) (list nil))
        (loop for changed = nil
              do (dolist (edge edges)
                   (when (walkability-coordinates-relax-edge edge fams)
                     (setf changed t)))
              while changed)
        (loop for zone being the hash-keys of fams using (hash-value family)
              do (setf (gethash (list source zone) table) family))))
    table))


(defun walkability-coordinates-relax-edge (edge fams)
  ;; Relaxes one undirected door edge (zone-a zone-b obstacle-clause) in both directions.
  ;; Returns true if either endpoint's family changed.
  (let ((changed nil))
    (destructuring-bind (zone-a zone-b obstacles) edge
      (dolist (direction (list (list zone-a zone-b) (list zone-b zone-a)))
        (let ((from-family (gethash (first direction) fams)))
          (when from-family
            (let* ((to (second direction))
                   (candidate (traversal-family-add-obstacles
                                from-family obstacles))
                   (merged (traversal-family-union
                             (gethash to fams) candidate)))
              (when (> (length merged) 32)
                (error "The minimal door-set family between two zones exceeds 32 ~
                        alternatives; the door layout is pathological."))
              (unless (equal merged (gethash to fams))
                (setf (gethash to fams) merged)
                (setf changed t)))))))
    changed))


;;;; ARRANGEMENT GEOMETRY ;;;;


(defun walkability-coordinates-boundary-segments (points)
  ;; The explicitly closed polygon's consecutive edges as pseudo-segments
  ;; (:boundary x1 y1 x2 y2).  BOUNDARY-WALL validation requires axis alignment;
  ;; repeat the check here as an invariant of this rectangular-cell arrangement.
  (when points
    (loop for (p1 p2) on points
          while p2
          unless (or (= (first p1) (first p2)) (= (second p1) (second p2)))
            do (error "Boundary edge ~A -> ~A is not axis-aligned." p1 p2)
          collect (list :boundary (first p1) (second p1) (first p2) (second p2)))))


(defun walkability-coordinates-orientation (segment)
  ;; :horizontal if SEGMENT's two endpoints share Y, :vertical if they share X.  A
  ;; diagonal segment is an authoring mistake to catch here, not a case to generalize
  ;; the geometry for.
  (let ((x1 (second segment)) (y1 (third segment))
        (x2 (fourth segment)) (y2 (fifth segment)))
    (cond ((= y1 y2) :horizontal)
          ((= x1 x2) :vertical)
          (t (error "Segment ~A (~A ~A ~A ~A) is not axis-aligned."
                    (first segment) x1 y1 x2 y2)))))


(defun walkability-coordinates-axis-coordinates (tagged-segments axis)
  ;; The sorted, deduplicated coordinates every segment contributes along AXIS (:x or
  ;; :y), as a vector of grid-line coordinates.  Location coordinates never contribute.
  (coerce (sort (remove-duplicates
                  (loop for (nil segment) in tagged-segments
                        append (if (eql axis :x)
                                 (list (second segment) (fourth segment))
                                 (list (third segment) (fifth segment))))
                  :test #'=)
                #'<)
          'vector))


(defun walkability-coordinates-interval-index (value coordinates)
  ;; The index of the open interval VALUE falls in: interval i spans coordinate i-1 to
  ;; coordinate i, with unbounded intervals 0 and (length COORDINATES) outside.
  (count-if (lambda (coordinate) (< coordinate value)) coordinates))


(defun walkability-coordinates-segment-interval-keys (segment xs ys)
  ;; The coverage keys of every cell edge-interval SEGMENT covers: (:v k r) is the
  ;; interval of vertical grid line k flanking row r; (:h m i) is the interval of
  ;; horizontal grid line m flanking column i.  Segment endpoints are themselves grid
  ;; coordinates, so a segment covers each interval entirely or not at all.
  (let* ((orientation (walkability-coordinates-orientation segment))
         (range (walkability-coordinates-along-range
                  segment (if (eql orientation :vertical) :vertical :horizontal))))
    (if (eql orientation :vertical)
      (let ((k (position (second segment) xs :test #'=))
            (rlo (position (car range) ys :test #'=))
            (rhi (position (cdr range) ys :test #'=)))
        (loop for r from (1+ rlo) to rhi collect (list :v k r)))
      (let ((m (position (third segment) ys :test #'=))
            (ilo (position (car range) xs :test #'=))
            (ihi (position (cdr range) xs :test #'=)))
        (loop for i from (1+ ilo) to ihi collect (list :h m i))))))


(defun walkability-coordinates-coverage-table (tagged-segments xs ys)
  ;; Marks every cell edge-interval each segment covers with the segment's (kind name).
  (let ((coverage (make-hash-table :test 'equal)))
    (dolist (tagged-segment tagged-segments)
      (destructuring-bind (kind segment) tagged-segment
        (dolist (key (walkability-coordinates-segment-interval-keys segment xs ys))
          (push (list kind (first segment)) (gethash key coverage)))))
    coverage))


(defun walkability-coordinates-supported-overlap-p
    (doors solids supported-door-solid-pairs)
  ;; A compound hard door is supported only when every one of its fixtures is above
  ;; every coincident solid.  Boundary and window entries can never appear in the pair
  ;; list, so either still makes this test fail.
  (every (lambda (door)
           (every (lambda (solid)
                    (member (list (second door) (second solid))
                            supported-door-solid-pairs
                            :test #'equal))
                  solids))
         doors))


(defun walkability-coordinates-door-class (doors)
  ;; Canonical parallel name/kind lists.  Names form the conjunctive obstacle clause;
  ;; kinds retain the distinction needed by doorway-location and stream-band handling.
  (let ((ordered (sort (copy-list doors) #'string<
                       :key (lambda (entry) (symbol-name (second entry))))))
    (list :door (mapcar #'second ordered) (mapcar #'first ordered))))


(defun walkability-coordinates-check-stream-contention (streams hard-doors)
  ;; The two contention rules for stream curtains, asked only of an interval no solid
  ;; covers.  Riding is directional rather than ordinary conjunctive passability, so a
  ;; curtain can neither share an interval with a hard door nor with a second curtain --
  ;; a crossing there would have no single ride direction.  Both are properties of what
  ;; the projection actually contains, which is why the caller applies the solid clip
  ;; first: curtains that meet only underneath a wall are both clipped away and never
  ;; reach a crossing, so they are not in contention at all.
  (when (and streams hard-doors)
    (error "Stream curtain(s) ~A share an interval with hard door(s) ~A; ~
            directional stream riding cannot be combined with an ordinary ~
            doorway clause."
           (mapcar #'second streams) (mapcar #'second hard-doors)))
  (when (rest streams)
    (error "Stream curtains ~A cover the same interval; a crossing there ~
            has no single ride direction."
           (mapcar #'second streams))))


(defun walkability-coordinates-classify-coverage
    (coverage &optional supported-door-solid-pairs)
  ;; Classifies each covered interval: :solid when any wall/window/boundary covers it,
  ;; or (:door obstacle-clause kind-list) for co-located gates/screens or one stream.
  ;; A stream curtain
  ;; overlapping a solid is silently clipped -- the solid wins.  A gate or screen above
  ;; every coincident solid is likewise clipped in this single-layer projection; its
  ;; upper-level crossing must be authored separately.  Any other hard-door/solid overlap
  ;; is contradictory.  Because the solid wins, clipping is decided before contention is:
  ;; the stream rules in WALKABILITY-COORDINATES-CHECK-STREAM-CONTENTION apply to the
  ;; open-interval branch only, where every entry survives into the projection.
  (let ((classified (make-hash-table :test 'equal)))
    (loop for key being the hash-keys of coverage using (hash-value entries)
          for solids = (remove-if-not (lambda (entry)
                                        (member (first entry) '(:wall :window :boundary)))
                                      entries)
          for doors = (remove-duplicates
                        (remove-if (lambda (entry)
                                     (member (first entry) '(:wall :window :boundary)))
                                   entries)
                        :key #'second)
          for streams = (remove-if-not (lambda (entry) (eql (first entry) :stream)) doors)
          for hard-doors = (remove :stream doors :key #'first)
          do (cond (solids
                    (when (and hard-doors
                               (not (walkability-coordinates-supported-overlap-p
                                      hard-doors solids supported-door-solid-pairs)))
                      (error "Door segment(s) ~A overlap solid segment(s) ~A on one ~
                              interval; a doorway cannot coincide with a solid partition."
                             (mapcar #'second hard-doors) (mapcar #'second solids)))
                    (setf (gethash key classified) :solid))
                   (doors
                    (walkability-coordinates-check-stream-contention streams hard-doors)
                    (setf (gethash key classified)
                          (walkability-coordinates-door-class doors)))))
    classified))


(defun walkability-coordinates-flood-fill (nx ny classified)
  ;; Unions cells across open (unclassified) intervals into zones: a 2D array of zone
  ;; ids over the (1+ NX) x (1+ NY) cell grid, unbounded outer cells included -- a
  ;; closed solid boundary isolates them on its own.
  (let ((zones (make-array (list (1+ nx) (1+ ny)) :initial-element nil))
        (zone-count 0))
    (dotimes (i (1+ nx))
      (dotimes (j (1+ ny))
        (when (null (aref zones i j))
          (setf (aref zones i j) zone-count)
          (let ((stack (list (list i j))))
            (loop while stack
                  do (destructuring-bind (ci cj) (pop stack)
                       (dolist (neighbor (walkability-coordinates-open-neighbors
                                           ci cj nx ny classified))
                         (when (null (aref zones (first neighbor) (second neighbor)))
                           (setf (aref zones (first neighbor) (second neighbor)) zone-count)
                           (push neighbor stack))))))
          (incf zone-count))))
    zones))


(defun walkability-coordinates-open-neighbors (i j nx ny classified)
  ;; The cells adjacent to cell (I J) across open intervals.
  (let ((neighbors nil))
    (when (and (< i nx) (null (gethash (list :v i j) classified)))
      (push (list (1+ i) j) neighbors))
    (when (and (>= i 1) (null (gethash (list :v (1- i) j) classified)))
      (push (list (1- i) j) neighbors))
    (when (and (< j ny) (null (gethash (list :h j i) classified)))
      (push (list i (1+ j)) neighbors))
    (when (and (>= j 1) (null (gethash (list :h (1- j) i) classified)))
      (push (list i (1- j)) neighbors))
    neighbors))


(defun walkability-coordinates-door-edges (classified zones)
  ;; The labeled zone graph: one (zone-a zone-b obstacle-clause) edge per door interval
  ;; that joins two distinct zones, deduplicated; an interval interior to one zone (a
  ;; walkaround exists) contributes nothing.
  (let ((edges nil))
    (loop for key being the hash-keys of classified using (hash-value class)
          when (and (listp class) (eql (first class) :door))
            do (destructuring-bind (axis line cross) key
                 (let ((zone-a (if (eql axis :v)
                                 (aref zones line cross)
                                 (aref zones cross line)))
                       (zone-b (if (eql axis :v)
                                 (aref zones (1+ line) cross)
                                 (aref zones cross (1+ line)))))
                   (unless (= zone-a zone-b)
                     (pushnew (list (min zone-a zone-b) (max zone-a zone-b) (second class))
                              edges :test #'equal)))))
    edges))


;;;; QUERY FUNCTIONS ;;;;


(define-query walkability-coordinates-location-coords ()
  (do (assign $positions nil)
      (doall (?location location)
        (if (bind (location-coords> ?location $x $y))
          (push (list ?location $x $y) $positions)
          (error "No LOCATION-COORDS> is defined for location ~A." ?location)))
      $positions))


(define-query walkability-coordinates-stream-specs ()
  ;; Default: no air streams.  -stream-passability, nested by wall-blower, redefines
  ;; this to gather one (gears swept-location destination sx sy dx dy width) spec per
  ;; wall-gears from HAS-POSITION, AIMED-AT, LOCATION-COORDS>, and STREAM-WIDTH
  ;; facts -- so this file never references blower relations itself.
  (do (assign $specs nil)
      $specs))


(define-query terrain-complaints (?arrangement)
  ;; Default: nothing to say about the vertical dimension.  -terrain-consistency, which
  ;; nests this file and -vertical, redefines this to return one complaint string per
  ;; edge span the arrangement contradicts -- so walking derivation stays usable in a
  ;; problem carrying no vertical model at all, exactly as the stream seam above keeps it
  ;; usable with no blowers.
  (do (assign $unexamined ?arrangement)
      (assign $complaints nil)
      $complaints))


(defun report-terrain-complaints (complaints)
  "Signal every terrain-consistency complaint together rather than one run at a time.
   See -terrain-consistency for the automatic invariant, the topology-review policies,
   and the cases where each deliberately abstains."
  (error "~%Terrain consistency check failed.~%~%~{~A~%~%~}~
          Each complaint above names an authored span that contradicts the derived walking ~
          arrangement, or a topology-review connectivity requirement that is unsatisfied. ~
          Fix the authored fact or add the missing traversal described above."
         complaints))


(defun walkability-coordinates-keep-arrangement (arrangement)
  "Keep ARRANGEMENT for read-only questions asked during search; see *WALKING-ARRANGEMENT*."
  (reject-worker-read-write 'walkability-coordinates-keep-arrangement)
  (setf *walking-arrangement* arrangement))


;;;; INITIALIZATION ;;;;


(defun walkability-coordinates-merge-family (authored derived)
  "The one family for a pair carrying both an AUTHORED and a DERIVED family: their
   kind-aware union.  Either may be NIL, the direct value, which the union must see as one
   empty clause -- hence a Lisp function rather than inline query code."
  (traversal-normalize-family
    (traversal-family-union (or authored (list nil)) (or derived (list nil)))))


(define-init-action derive-walking-from-segments
  ;; Derives the walk-kind traversal facts (and their directed form for rides into stream
  ;; destinations) from the
  ;; problem's raw segment geometry -- see the file header for the region-connectivity
  ;; derivation.  Runs only when the problem has asserted WALL-SEGMENT>, EDGE-SEGMENT>,
  ;; or BOUNDARY-WALL -- inert otherwise, so a problem that hand-authors its own walking
  ;; facts is unaffected.  Only one direction per symmetric pair is asserted: traverse-via
  ;; has no ">" suffix, so WW mirrors it both ways itself; a pair whose ride edges
  ;; widen a destination's inbound direction gets its two explicit traverse-via>
  ;; directions instead, never both kinds.  A pair at different levels is skipped, and a
  ;; pair already authored in the same relation gets the union of the two families.
  0
  ()
  (or (exists (?wall wall)
        (bind (wall-segment> ?wall $x1 $y1 $x2 $y2 $z)))
      (exists (?edge edge)
        (bind (edge-segment> ?edge $x1 $y1 $x2 $y2 $z)))
      (bind (boundary-wall $trigger-boundary)))
  ()
  (assert
    (do (assign $walls (append (wall-segment-records) (edge-segment-records)))
        (assign $gates (gate-segment-records))
        (assign $windows (window-segment-records))
        (assign $screens (screen-segment-records))
        (assign $boundary (if (bind (boundary-wall $boundary-points)) $boundary-points))
        (assign $stream-specs (walkability-coordinates-stream-specs))
        (assign $supported-door-solids
                (walkability-coordinates-supported-door-solid-pairs))
        (assign $positions (walkability-coordinates-location-coords))
        (assign $arrangement (walkability-coordinates-build-arrangement
                               $positions $walls $gates $windows $screens $stream-specs
                               $boundary $supported-door-solids))
        (assign $terrain-complaints (terrain-complaints $arrangement))
        (if $terrain-complaints
          (report-terrain-complaints $terrain-complaints))
        (walkability-coordinates-keep-arrangement $arrangement)
        (ww-loop for ($place $drive) in (walkability-coordinates-stream-places $arrangement)
                 do (in-stream> $place $drive))
        (doall (?source location)
          (doall (?destination location)
            (if (and (member ?destination
                             (rest (member ?source (gethash 'location *types*))))
                     (= (location-elevation ?source) (location-elevation ?destination)))
              (do (assign $spec (walkability-coordinates-pair-spec
                                  $arrangement ?source ?destination))
                  (if $spec
                    (if (eql (first $spec) :sym)
                      (do (assign $family (second $spec))
                          (if (bind (traverse-via ?source $authored ?destination))
                            (assign $family (walkability-coordinates-merge-family
                                              $authored $family)))
                          (traverse-via ?source $family ?destination))
                      (do (assign $forward (second $spec))
                          (assign $backward (third $spec))
                          (if (bind (traverse-via> ?source $authored-forward ?destination))
                            (assign $forward (walkability-coordinates-merge-family
                                               $authored-forward $forward)))
                          (if (bind (traverse-via> ?destination $authored-backward ?source))
                            (assign $backward (walkability-coordinates-merge-family
                                                $authored-backward $backward)))
                          (traverse-via> ?source $forward ?destination)
                          (traverse-via> ?destination $backward ?source))))
                  (assign $ride (walkability-coordinates-pair-ride
                                  $arrangement ?source ?destination))
                  (if $ride
                    (ride-via> ?source (first $ride) (second $ride) ?destination))
                  (assign $ride (walkability-coordinates-pair-ride
                                  $arrangement ?destination ?source))
                  (if $ride
                    (ride-via> ?destination (first $ride) (second $ride) ?source))))))
        (convert-databases-to-integers))))


;;; *WALKING-ARRANGEMENT* is not registered with REGISTER-WORKER-READ-CONFIGURATION: it holds
;;; hash tables and arrays, which the worker configuration copier refuses.  Workers only read
;;; it, and WALKABILITY-COORDINATES-KEEP-ARRANGEMENT, its only setter, already rejects a write
;;; while worker snapshots are published.
