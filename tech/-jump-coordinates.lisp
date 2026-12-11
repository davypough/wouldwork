;;; Filename: -jump-coordinates.lisp

;;; Jump coordinates substrate: works out from coordinates which locations are near enough,
;;; across open floor, for an agent to jump straight from one to a top at the other (told
;;; by D, 2026-12-10; jump.lisp owns the jump itself).  Nested under jump; inert unless the
;;; problem asserts WALL-SEGMENT>, EDGE-SEGMENT>, or BOUNDARY-WALL.
;;;
;;; Two locations qualify when they are at one level, no farther apart than
;;; *HORIZONTAL-REACH-LIMIT*, and the straight line between them crosses no wall, edge,
;;; window, boundary, or wall blower's stream.  The gates and screens it crosses become the
;;; fact's conjunctive list, which the agent must be able to pass.  A jump over a wall or an
;;; edge, or to another level, is still written as a traversal clause.
;;;
;;; REQUIRES:
;;;   types     : location
;;;   nested    : -reachability-coordinates (*horizontal-reach-limit* and its straight-line
;;;               tests); -walkability-coordinates (location coordinates, boundary segments,
;;;               wall streams); -segment-geometry; -vertical (location-elevation);
;;;               -traversal (traversal-canonical-clause)
;;; PROVIDES:
;;;   relation  : (jump-via location $list location)  --  symmetric, derived only
;;;   init      : derive-jumps-from-segments

(include-tech -reachability-coordinates)
(include-tech -walkability-coordinates)
(include-tech -segment-geometry)
(include-tech -vertical)
(include-tech -traversal)

(in-package :ww)


(define-static-relations
  (jump-via location $list location))  ;open floor within jumping distance; gates and screens all passable


(defun jump-coordinates-pair-spec (point-a point-b solids doors limit)
  "Return (:jump BARRIERS) when POINT-B is within a jump of POINT-A across open floor, or NIL
   when it is not.  Each point is (location x y); SOLIDS and DOORS are (name x1 y1 x2 y2)
   records.  BARRIERS is the gates and screens among DOORS that the line crosses."
  (destructuring-bind (x1 y1) (rest point-a)
    (destructuring-bind (x2 y2) (rest point-b)
      (when (and (reachability-coordinates-within-limit-p x1 y1 x2 y2 limit)
                 (notany (lambda (solid)
                           (reachability-coordinates-crosses-p x1 y1 x2 y2 solid t))
                         solids))
        (list :jump
              (traversal-canonical-clause
                (loop for door in doors
                      when (reachability-coordinates-crosses-p x1 y1 x2 y2 door t)
                        collect (first door))))))))


(defun jump-coordinates-stream-sides (spec)
  "The four sides of a wall blower's stream, each a (blower x1 y1 x2 y2) record.  SPEC is
   from WALKABILITY-COORDINATES-STREAM-SPECS."
  (destructuring-bind (blower swept-location destination sx sy dx dy width) spec
    (declare (ignore swept-location destination))
    (let* ((half (/ width 2))
           (x-margin (if (= sx dx) half 0))
           (y-margin (if (= sx dx) 0 half))
           (x-lo (- (min sx dx) x-margin))
           (x-hi (+ (max sx dx) x-margin))
           (y-lo (- (min sy dy) y-margin))
           (y-hi (+ (max sy dy) y-margin)))
      (list (list blower x-lo y-lo x-hi y-lo)
            (list blower x-lo y-hi x-hi y-hi)
            (list blower x-lo y-lo x-lo y-hi)
            (list blower x-hi y-lo x-hi y-hi)))))


(define-init-action derive-jumps-from-segments
  ;; Asserts one JUMP-VIA fact for each pair of locations in a jump's reach.  WW mirrors it.
  ;; Runs on the same trigger as the walking and reach derivations.
  0
  ()
  (or (exists (?wall wall)
        (bind (wall-segment> ?wall $x1 $y1 $x2 $y2 $z)))
      (exists (?edge edge)
        (bind (edge-segment> ?edge $x1 $y1 $x2 $y2 $z)))
      (bind (boundary-wall $trigger-boundary)))
  ()
  (assert
    (do (assign $positions (walkability-coordinates-location-coords))
        (assign $boundary (if (bind (boundary-wall $boundary-points)) $boundary-points))
        (assign $stream-specs (walkability-coordinates-stream-specs))
        (assign $solids (append (wall-segment-records)
                                (edge-segment-records)
                                (window-segment-records)
                                (walkability-coordinates-boundary-segments $boundary)
                                (mapcan #'jump-coordinates-stream-sides $stream-specs)))
        (assign $doors (append (gate-segment-records) (screen-segment-records)))
        (doall (?source location)
          (doall (?destination location)
            (if (and (member ?destination
                             (rest (member ?source (gethash 'location *types*))))
                     (= (location-elevation ?source) (location-elevation ?destination)))
              (do (assign $spec (jump-coordinates-pair-spec
                                  (assoc ?source $positions) (assoc ?destination $positions)
                                  $solids $doors *horizontal-reach-limit*))
                  (if $spec
                    (jump-via ?source (second $spec) ?destination))))))
        (convert-databases-to-integers))))
