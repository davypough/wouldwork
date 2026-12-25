;;; Filename: -jump-coordinates.lisp

;;; Jump coordinates substrate: works out from coordinates which locations are near enough,
;;; across open floor, for an agent to jump straight from one to a top at the other (told
;;; by D, 2026-12-10; jump.lisp owns the jump itself).  Nested under jump; inert unless the
;;; problem asserts WALL-SEGMENT>, EDGE-SEGMENT>, or BOUNDARY-WALL.
;;;
;;; Two locations qualify when they are at one level, no farther apart than
;;; *HORIZONTAL-REACH-LIMIT*, and the straight line between them crosses no wall, edge,
;;; window, boundary, or wall blower's stream.  The gates and screens it crosses become the
;;; fact's conjunctive list, which the agent must be able to pass.  A jump over a wall is
;;; still written as a traversal clause.
;;;
;;; Edge jumps (agreed with D, 2026-12-22).  With *DERIVE-EDGE-JUMPS* on, each edge's jumps are
;;; worked out too, as ordinary TRAVERSE-VIA jump clauses, for each pair of locations that:
;;;   - are no farther apart than *HORIZONTAL-REACH-LIMIT*;
;;;   - have exactly one edge between them, whose base is the lower location's level and whose
;;;     top is the higher's, and no wall, window, boundary or wall blower's stream;
;;;   - have no jump clause already written, either way.  What the problem writes stands, so a
;;;     one-way drop stays one way; a written staircase or ladder is kept beside the new clause.
;;; The clause names the edge and each gate and screen crossed, except one no higher than the
;;; upper floor, which is never in the way.  Heights are left to the jump itself: the way down
;;; is free, and the way up needs a launch within *VERTICAL-REACH-LIMIT* of the upper floor.
;;; (EDGE-JUMP-DISALLOWED> a b), read both ways, withholds one pair, such as two floors one
;;; above the other that a diagram draws side by side.  Naming a pair that would have no such
;;; jump is an error.  A longer jump, or one out of a stream, is still written.  The setting is
;;; off by default, since a problem may write jumps for only some of the pairs an edge parts.
;;;
;;; REQUIRES:
;;;   types     : location
;;;   nested    : -reachability-coordinates (*horizontal-reach-limit* and its straight-line
;;;               tests); -walkability-coordinates (location coordinates, boundary segments,
;;;               wall streams); -segment-geometry; -vertical (location-elevation);
;;;               -traversal (traverse-via, traverse-via>, traversal-canonical-clause,
;;;               traversal-clause-marker-kinds)
;;; PROVIDES:
;;;   parameter : *derive-edge-jumps*, default NIL -- a problem turns it on with DEFPARAMETER
;;;               after including its parent tech
;;;   relation  : (jump-via location $list location)  --  symmetric, derived only;
;;;               (edge-jump-disallowed> location location)  --  authored
;;;   queries   : edge-jump-clause-between, edge-jump-authored, edge-jump-withheld,
;;;               edge-jump-unused-disallowals, edge-jump-edge-records, edge-jump-door-records
;;;   init      : derive-jumps-from-segments, derive-edge-jumps-from-segments

(include-tech -reachability-coordinates)
(include-tech -walkability-coordinates)
(include-tech -segment-geometry)
(include-tech -vertical)
(include-tech -traversal)

(in-package :ww)


(defparameter *derive-edge-jumps* nil
  "Whether the jumps across each edge are worked out from coordinates.")


(define-static-relations
  (jump-via location $list location)  ;open floor within jumping distance; gates and screens all passable
  (edge-jump-disallowed> location location))  ;withholds one derived edge jump, read both ways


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


(defun edge-jump-clause (point-a point-b low high solids edges doors limit)
  "The canonical jump clause across the single edge between POINT-A and POINT-B, whose floors
   are at LOW and HIGH, or NIL.  Each point is (location x y); SOLIDS are (name x1 y1 x2 y2)
   records, and EDGES and DOORS also carry their base and top."
  (let ((crossed (remove-if-not (lambda (edge)
                                  (reachability-coordinates-crosses-p
                                    (second point-a) (third point-a)
                                    (second point-b) (third point-b) edge t))
                                edges)))
    (when (and (= (length crossed) 1)
               (< low high)
               (= (sixth (first crossed)) low)
               (= (seventh (first crossed)) high))
      (let ((spec (jump-coordinates-pair-spec
                    point-a point-b solids
                    (remove-if (lambda (door) (<= (seventh door) high)) doors)
                    limit)))
        (when spec
          (traversal-canonical-clause (cons (first (first crossed)) (second spec))))))))


(defun jump-clause-in-family-p (family)
  "Whether some clause of the traversal FAMILY is a jump."
  (some (lambda (clause) (member 'jump (traversal-clause-marker-kinds clause)))
        family))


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


;;;; EDGE JUMPS ;;;;


(define-init-action derive-edge-jumps-from-segments
  ;; Adds the jump clause of each pair of locations that one edge parts, when the problem asks
  ;; for it.  TRAVERSE-VIA has no ">" suffix, so WW mirrors it.
  0
  ()
  (and *derive-edge-jumps*
       (exists (?edge edge)
         (bind (edge-segment> ?edge $x1 $y1 $x2 $y2 $z))))
  ()
  (assert
    (do (assign $positions (walkability-coordinates-location-coords))
        (assign $boundary (if (bind (boundary-wall $boundary-points)) $boundary-points))
        (assign $stream-specs (walkability-coordinates-stream-specs))
        (assign $solids (append (wall-segment-records)
                                (window-segment-records)
                                (walkability-coordinates-boundary-segments $boundary)
                                (mapcan #'jump-coordinates-stream-sides $stream-specs)))
        (assign $edges (edge-jump-edge-records))
        (assign $doors (edge-jump-door-records))
        (assign $unused (edge-jump-unused-disallowals $positions $solids $edges $doors))
        (if $unused
          (error "EDGE-JUMP-DISALLOWED> names pairs with no derived edge jump: ~S" $unused))
        (doall (?source location)
          (doall (?destination location)
            (if (and (member ?destination
                             (rest (member ?source (gethash 'location *types*))))
                     (not (edge-jump-withheld ?source ?destination)))
              (do (assign $clause (edge-jump-clause-between ?source ?destination
                                                            $positions $solids $edges $doors))
                  (if $clause
                    (do (assign $family (list $clause))
                        (if (bind (traverse-via ?source $authored ?destination))
                          (assign $family (walkability-coordinates-merge-family
                                            $authored $family)))
                        (traverse-via ?source $family ?destination)))))))
        (convert-databases-to-integers))))


(define-query edge-jump-unused-disallowals (?positions ?solids ?edges ?doors)
  ;; Each disallowed pair that would have no edge jump anyway.
  (do (assign $unused nil)
      (doall (?a location)
        (doall (?b location)
          (if (and (edge-jump-disallowed> ?a ?b)
                   (not (edge-jump-clause-between ?a ?b ?positions ?solids ?edges ?doors)))
            (push (list ?a ?b) $unused))))
      $unused))


(define-query edge-jump-clause-between
    (?a location ?b location ?positions ?solids ?edges ?doors)
  ;; The jump clause to derive for the pair, or NIL.
  (if (not (edge-jump-authored ?a ?b))
    (do (assign $a-level (location-elevation ?a))
        (assign $b-level (location-elevation ?b))
        (edge-jump-clause (assoc ?a ?positions) (assoc ?b ?positions)
                          (min $a-level $b-level) (max $a-level $b-level)
                          ?solids ?edges ?doors *horizontal-reach-limit*))))


(define-query edge-jump-authored (?a location ?b location)
  ;; Whether the problem itself writes a jump clause for the pair, either way.
  (or (and (bind (traverse-via ?a $symmetric ?b))
           (jump-clause-in-family-p $symmetric))
      (and (bind (traverse-via> ?a $forward ?b))
           (jump-clause-in-family-p $forward))
      (and (bind (traverse-via> ?b $backward ?a))
           (jump-clause-in-family-p $backward))))


(define-query edge-jump-withheld (?a location ?b location)
  (or (edge-jump-disallowed> ?a ?b)
      (edge-jump-disallowed> ?b ?a)))


(define-query edge-jump-edge-records ()
  ;; Every edge as (name x1 y1 x2 y2 base top).
  (do (assign $records nil)
      (doall (?edge edge)
        (if (bind (edge-segment> ?edge $x1 $y1 $x2 $y2 $z))
          (do (assign $base (base ?edge))
              (assign $top (top ?edge))
              (push (list ?edge $x1 $y1 $x2 $y2 $base $top) $records))))
      $records))


(define-query edge-jump-door-records ()
  ;; Every gate and screen as (name x1 y1 x2 y2 base top).
  (do (assign $records nil)
      (doall (?gate gate)
        (if (bind (gate-segment> ?gate $gx1 $gy1 $gx2 $gy2 $gz))
          (do (assign $gate-base (base ?gate))
              (assign $gate-top (top ?gate))
              (push (list ?gate $gx1 $gy1 $gx2 $gy2 $gate-base $gate-top) $records))))
      (doall (?screen screen)
        (if (bind (screen-segment> ?screen $sx1 $sy1 $sx2 $sy2 $sz))
          (do (assign $screen-base (base ?screen))
              (assign $screen-top (top ?screen))
              (push (list ?screen $sx1 $sy1 $sx2 $sy2 $screen-base $screen-top) $records))))
      $records))
