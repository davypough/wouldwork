;;; Filename: -vertical.lisp

;;; Vertical substrate: one model of where an object sits in the vertical dimension,
;;; replacing the role-branching elevation rules scattered across -elevation,
;;; -support-elevation, and beam-relay.  Three terms, of which only the first is stored:
;;;
;;;   height  --  an object's extent along its own axis, base to top.  A property of the
;;;               object, not of its orientation: a wall-repeater is a one-unit rod
;;;               however it is mounted, so its height is 1 like any other repeater's.
;;;   base    --  the absolute level of the object's lowest point.
;;;   top     --  base plus height when the object's axis is vertical, base alone when it
;;;               is not.  Computed, never stored.
;;;
;;; Base is structural rather than declared.  An object that rests on something derives
;;; its base from that support's top, following ON, then HOLDING, then HAS-LOCATION, then
;;; HAS-POSITION, bottoming out at a location's own level.  An object fixed in space has
;;; its base authored -- a location or apparatus through its point coordinates, a named
;;; segment through its shared endpoint z, and anything without coordinates through
;;; HAS-ELEVATION -- or defaulted by type.  No declaration distinguishes the resting case
;;; from the fixed one; the object's structure does.  "Anchor" is not a separate concept
;;; here: a beam anchor is always the anchoring object's TOP.
;;;
;;; The three achievable connector anchor heights fall out of this with no special case,
;;; measured from the floor the agent stands on: on the ground, base = floor and
;;; top = floor + 1; on a box, the box's top is floor + 1 so the connector's top is
;;; floor + 2; on a tray held by a standing agent, the tray's top is the agent's, floor + 3/2,
;;; and the connector's top is floor + 5/2.
;;;
;;; A tray is 1/10 thick.  Held, its TOP is *HELD-TRAY-HEIGHT* above its holder's base, or at
;;; the holder's own top when that is NIL; its thickness is inside that height, not on top of it
;;; (measured in cloud-bouncer, 2026-12-22: 2.05 m).
;;;
;;; REQUIRES:
;;;   nested   : -height (has-height), -elevation (has-elevation), -location-coordinates
;;;              (location-coords>), -apparatus-coordinates (apparatus-coords>),
;;;              -segment-geometry (named segment coordinates),
;;;              -support-occupancy (on), -location (has-location), -position
;;;              (has-position), -holding (holding)
;;; PROVIDES:
;;;   types     : vertical-object  --  everything with a place in the vertical model
;;;   parameter : *vertical-type-constants*  --  per-type height default, axis, and
;;;               base default
;;;   parameter : *held-tray-height*  --  how high a held tray's top is above its holder's
;;;               base; NIL for the holder's own height
;;;   queries   : base, top, fixed-base, unsupported-base, held-tray-base, object-height,
;;;               location-elevation, location-level
;;;
;;; LOCATION-ELEVATION is memoized, and that is only sound because a location's level
;;; is state-independent: a location is never ON anything, never held, and has no
;;; HAS-LOCATION or HAS-POSITION of its own, so all four of BASE's dynamic binds fail
;;; and it falls through to FIXED-BASE's static coordinate.  The memo therefore sits at
;;; a fixed entry point, and the overridable rule is the separate LOCATION-LEVEL seam:
;;; a technology redefines that one, and inherits the memo rather than displacing it.
;;; The contract a redefinition must keep is that LOCATION-LEVEL reads only static
;;; relations.  -floor-blowing's override does -- LOCATION-COORDS>, HAS-ELEVATION and
;;; AIMED-AT are all static.  One that read a dynamic relation would be served a stale
;;; value here, and would also invalidate -traversal's segment cache downstream.
;;;
;;; WALL-GEARS and WALL-BLOWER are deliberately absent from the table.  Their
;;; HAS-ELEVATION is a stream elevation read by -gears-fan's BLOWER-ELEVATION, not the
;;; base of a solid, and folding them in would give one relation two meanings again.

(include-tech -height)
(include-tech -elevation)
(include-tech -location-coordinates)
(include-tech -apparatus-coordinates)
(include-tech -segment-geometry)
(include-tech -support-occupancy)
(include-tech -location)
(include-tech -position)
(include-tech -holding)

(in-package :ww)


(define-optional-types
  agent box connector jammer tray fan
  gate screen wall edge floor-repeater wall-repeater
  transmitter receiver gun switch
  pressure-plate toggle-plate floor-blower angled-blower stationary-mine pedestal axe)


(define-types
  vertical-object
    (either location agent box connector jammer tray fan
            gate screen wall edge floor-repeater wall-repeater
            transmitter receiver gun switch
            pressure-plate toggle-plate floor-blower angled-blower stationary-mine pedestal
            axe))


(defparameter *vertical-type-constants*
  '((location          0   :none       0)   ;a location is a point; its level is its own
    (agent             3/2 :vertical   0)
    (box               1   :vertical   0)
    (connector         1   :vertical   0)
    (jammer            1   :vertical   0)
    (stationary-mine   1   :vertical   0)   ;rests on the floor; a 1 m stream strikes it
    (pedestal          1   :vertical   0)   ;a fixed support standing on its location's floor
    (tray              1/10 :vertical  0)   ;0.1 m, as an axe (told, D, 2026-12-22)
    (fan               0   :vertical   0)
    (axe               1/10 :vertical  0)   ;0.1 m, blocks a beam it spans (told, D, 2026-12-18)
    (pressure-plate    0   :vertical   0)   ;flush with the floor it is positioned on
    (toggle-plate      0   :vertical   0)
    (floor-blower      0   :vertical   0)
    (angled-blower     0   :vertical   0)
    (gate              4   :vertical   0)
    (screen            4   :vertical   0)
    (wall              4   :vertical   0)
    (edge              3/2 :vertical   0)
    (floor-repeater    1   :vertical   0)   ;stands on the floor
    (wall-repeater     1   :horizontal 1)   ;projection from its wall; descriptive only
    (transmitter       0   :none       1)
    (receiver          0   :none       1)
    (switch            0   :none       1)
    (gun               0   :none       1))
  "Per-type constants, in (TYPE HEIGHT-DEFAULT AXIS BASE-DEFAULT) form.  The axis says
   whether an object's height raises its top above its base: :VERTICAL does, :HORIZONTAL
   and :NONE do not.  The base default is where an object of that type sits when nothing
   says otherwise: 0 for anything standing on a floor, and 1 for wall-mounted apparatus,
   which hangs at about chest height.  That 1 is the same number APPARATUS-COORDS>
   registers as its third coordinate's default, for the same reason -- the relation lets a
   problem write the level inline, and this table supplies it when the problem carries no
   coordinates at all.  The types are disjoint leaves, so an object matches at most one
   entry and the order is presentational only.  A problem overrides a HEIGHTED-OBJECT's
   height with HAS-HEIGHT, and an ELEVATED-OBJECT's fixed base with coordinates or
   HAS-ELEVATION.  Other types intentionally keep the table's fixed height or derive their
   base structurally.
   A height on a non-vertical axis is DESCRIPTIVE ONLY: TOP ignores it, and every other
   OBJECT-HEIGHT consumer takes an argument type that admits no such object, so the number
   records the object's shape without entering any computation.  See repeater.lisp for the
   one instance -- a wall-repeater's projection from its wall -- and for why Phase 2
   declined to cross-check it against the coordinates.")


(define-static-relations
  (vertical-profile> vertical-object $rational $keyword $rational))


(define-problem-helper derive-vertical-profile-literals (literals)
  "Derive (VERTICAL-PROFILE> <object> <height-default> <axis> <base-default>) for every
   instance of every type in *VERTICAL-TYPE-CONSTANTS*, so the queries read an object's
   type constants as a static fact rather than handing the object to plain Lisp.  Runs
   as an initialization literal generator; the table's types are disjoint leaves, and
   the duplicate fluent key check rejects an object that two entries would both claim."
  (declare (ignore literals))
  (loop for (type height axis base) in *vertical-type-constants*
        append (mapcar (lambda (object)
                         (list 'vertical-profile> object height axis base))
                       (init-type-instances type))))


(register-init-literal-generator 'derive-vertical-profile-literals)


(defparameter *held-tray-height* nil
  "How high the top of a held tray is above its holder's base, thickness included, or NIL for
   the holder's own height.  A problem sets it with DEFPARAMETER after its INCLUDE-TECHs.")


(defparameter *location-elevation-cache* (make-hash-table :test #'eq)
  "Memoizes LOCATION-ELEVATION by location.  A location's level is state-independent -- see
   the file header -- so each location is resolved once for the whole problem instance rather
   than on every mobility query.  DEFPARAMETER (not DEFVAR) so the cache resets every time
   this file is respliced and loaded for a different problem.")


(define-query base (?object vertical-object)
  ;; The absolute level of the object's lowest point, derived from whatever the object
  ;; rests on.  An object resting on a support takes that support's top; a held object
  ;; takes its holder's top; an object merely at a location or positioned at one takes
  ;; that location's own level.  ON precedes HAS-LOCATION because a movable occupant
  ;; keeps its location fact while resting on a support, and HOLDING precedes it for the
  ;; same reason.  An object resting on nothing is fixed in space; see FIXED-BASE.
  (if (bind (on ?object $support))
    (top $support)
    (if (bind (holding $holder ?object))
      (if (tray ?object)
        (held-tray-base $holder ?object)
        (top $holder))
      (if (bind (has-location ?object $location))
        (unsupported-base ?object $location)
        (if (bind (has-position ?object $site))
          (fixed-base $site)
          (fixed-base ?object))))))


(define-query held-tray-base (?holder agent ?tray tray)
  ;; Where the underside of ?TRAY is while ?HOLDER holds it.
  (- (+ (base ?holder)
        (or *held-tray-height* (object-height ?holder)))
     (object-height ?tray)))


(define-query unsupported-base (?object vertical-object ?location location)
  ;; The base of ?OBJECT at ?LOCATION with nothing under it: the location's own level.  An
  ;; overridable seam: -floor-blowing redefines it for a box held up by a floor stream.
  (do ?object
      (fixed-base ?location)))


(defun location-elevation-value (state location)
  "Return LOCATION's level, computing it once per location for this problem instance.
   LOCATION-LEVEL is called through SYMBOL-FUNCTION because it is an overridable seam: the
   definition that must run is whichever technology installed last, not the one visible when
   this file compiled.  Memoized; see *LOCATION-ELEVATION-CACHE*."
  (multiple-value-bind (cached present) (gethash location *location-elevation-cache*)
    (if present
      cached
      (setf (gethash location *location-elevation-cache*)
            (funcall (symbol-function 'location-level) state location)))))


(define-query fixed-base (?object vertical-object)
  ;; The authored level of an object that rests on nothing.  A location carries its level
  ;; as LOCATION-COORDS>'s third coordinate, a wall-mounted fixture as APPARATUS-COORDS>'s,
  ;; and a named segment as its segment relation's trailing coordinate, each defaulting per
  ;; relation.  A coordinate-free fixture or floor repeater uses HAS-ELEVATION, and an
  ;; object with no authored base falls back to its type's base default.  A floor repeater
  ;; is excluded from the mounting coordinate on purpose:
  ;; it stands on the floor, so its base defaults to 0 rather than to the wall-mounting
  ;; default of 1.  The coordinate substrates cross-check anything that declares its level
  ;; twice.
  (cond
    ((bind (location-coords> ?object $x $y $z)) $z)
    ((and (not (floor-repeater ?object))
          (bind (apparatus-coords> ?object $ax $ay $az)))
     $az)
    ((bind (wall-segment> ?object $wx1 $wy1 $wx2 $wy2 $wz)) $wz)
    ((bind (edge-segment> ?object $ex1 $ey1 $ex2 $ey2 $ez)) $ez)
    ((bind (gate-segment> ?object $gx1 $gy1 $gx2 $gy2 $gz)) $gz)
    ((bind (screen-segment> ?object $sx1 $sy1 $sx2 $sy2 $sz)) $sz)
    ((bind (has-elevation ?object $level)) $level)
    ((bind (vertical-profile> ?object $default-height $axis $default-base)) $default-base)))


(define-query location-elevation (?location location)
  ;; A location's own floor level: the name every caller uses, and the one place the value
  ;; is memoized.  It is deliberately not the overridable seam -- an override here would
  ;; replace the memo along with the rule -- so it delegates to LOCATION-LEVEL and a
  ;; technology redefines that instead.  See *LOCATION-ELEVATION-CACHE*.
  (location-elevation-value state ?location))


(define-query location-level (?location location)
  ;; The overridable rule behind LOCATION-ELEVATION: BASE narrowed to a location.  It exists
  ;; as a named seam rather than inlined at its callers so that a technology can override the
  ;; level for its own domain without every caller having to know -- -floor-blowing redefines
  ;; it so an undeclared location that some floor drive aims at hovers in the air rather than
  ;; sitting on the ground.  A redefinition may read only static relations; see the file
  ;; header for why.
  (base ?location))


(define-query top (?object vertical-object)
  ;; Base plus height along a vertical axis, base alone otherwise.  A wall-repeater's
  ;; height projects horizontally from the wall it hangs on and so cannot raise its tip.
  (if (and (bind (vertical-profile> ?object $default-height $axis $default-base))
           (eq $axis :vertical))
    (+ (base ?object) (object-height ?object))
    (base ?object)))


(define-query object-height (?object vertical-object)
  ;; The object's own extent along its axis: authored, or this type's default.
  (if (bind (has-height ?object $height))
    $height
    (if (bind (vertical-profile> ?object $default-height $axis $default-base))
      $default-height)))


;; Each worker owns the lazy technology caches it can populate.
(register-worker-read-memo '*location-elevation-cache* :empty-table)
