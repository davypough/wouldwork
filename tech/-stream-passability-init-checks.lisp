;;; Filename: -stream-passability-init-checks.lisp

;;; Initialization validation for coordinate-derived air streams.


(in-package :ww)


(define-init-check stream-passability-init-check (literals)
  (check-init-stream-consistency literals))


(define-init-check-helper check-init-stream-consistency (literals)
  "In a coordinate-driven problem (WALL-SEGMENT>, EDGE-SEGMENT>, or BOUNDARY-WALL
   asserted), every declared wall-gears or wall-blower stream must be derivable: a positioned
   HAS-POSITION swept location and AIMED-AT destination.  Whenever both endpoint coordinates
   are known, they must be distinct and axis-aligned.  Endpoint levels, defaulting to zero
   when unauthored, must match because the stream is horizontal, and the stream elevation
   must be strictly above that floor.  Where the endpoints have coordinates, a SCREEN-STOP
   a stream names must lie on the stream before the first SCREEN-SEGMENT> it crosses, and a
   stream crossing none must name none.  A stream crossing a screen may name none: the
   sweep and the mine's ride error at run time if one is ever needed.  A GATE-STOP must
   likewise name the first gate the stream crosses and a location before it.  Any STREAM-WIDTH
   override must name a wall-gears or wall-blower and give a positive width."
  (let ((coordinate-driven-p
          (or (positive-init-literals-with-relation 'wall-segment> literals)
              (positive-init-literals-with-relation 'edge-segment> literals)
              (positive-init-literals-with-relation 'boundary-wall literals)))
        (positions (init-location-xy-map literals))
        (levels (init-location-level-map literals)))
    (dolist (drive
              (append (init-type-instances 'wall-gears)
                      (init-type-instances 'wall-blower)))
      (init-check-wall-stream-geometry
        drive positions levels literals coordinate-driven-p)
      (init-check-wall-stream-screen-stop drive positions literals)
      (init-check-wall-stream-gate-stop drive positions literals)))
  (dolist (literal (init-literals-with-relation 'stream-width literals))
    (destructuring-bind (gears width)
        (rest (init-literal-proposition literal))
      (unless (or (init-type-member-p gears 'wall-gears)
                  (init-type-member-p gears 'wall-blower))
        (fail-init-check nil "~%STREAM-WIDTH names ~S, which is not a declared wall-gears or wall-blower instance.~%~
                Literal: ~S"
               gears (init-literal-proposition literal)))
      (unless (and (rationalp width) (plusp width))
        (fail-init-check nil "~%STREAM-WIDTH of ~S must be a positive rational.~%~
                Literal: ~S"
               gears (init-literal-proposition literal))))))


(define-init-check-helper init-check-wall-stream-geometry
    (drive positions levels literals coordinate-driven-p)
  (let* ((swept (init-blower-drive-related-location 'has-position drive literals))
         (destination (init-blower-drive-related-location 'aimed-at drive literals))
         (swept-point (and swept (gethash swept positions)))
         (destination-point (and destination (gethash destination positions))))
    (when (and coordinate-driven-p (not swept-point))
      (fail-init-check nil "~%Wall-gears in a coordinate-driven problem has no positioned swept location.~%~
              ~S needs a HAS-POSITION location with LOCATION-COORDS> coordinates."
             drive))
    (when (and coordinate-driven-p (not destination-point))
      (fail-init-check nil "~%Wall-gears in a coordinate-driven problem has no positioned destination.~%~
              ~S needs an AIMED-AT destination with LOCATION-COORDS> coordinates."
             drive))
    (when (and swept-point destination-point
               (equal swept-point destination-point))
      (fail-init-check nil "~%The air stream of ~S has coincident swept location and destination.~%~
              Swept location: ~S at ~S~%~
              Destination:    ~S at ~S"
             drive swept swept-point destination destination-point))
    (when (and swept-point destination-point
               (/= (first swept-point) (first destination-point))
               (/= (second swept-point) (second destination-point)))
      (fail-init-check nil "~%The air stream of ~S is not axis-aligned.~%~
              Swept location: ~S at ~S~%~
              Destination:    ~S at ~S~%~
              The swept location and destination must share an X or Y coordinate."
             drive swept swept-point destination destination-point))
    (let ((swept-level (gethash swept levels 0))
          (destination-level (gethash destination levels 0)))
      (when (/= swept-level destination-level)
        (fail-init-check
          nil
          "~%The horizontal air stream of ~S connects locations at different levels.~%~
           Swept location: ~S at level ~S~%~
           Destination:    ~S at level ~S~%~
           Give both endpoint locations the same level."
          drive swept swept-level destination destination-level))
      (let ((stream-literal
              (init-blower-drive-relation-literal 'has-elevation drive literals)))
        (let ((stream-level
                (if stream-literal
                  (third (init-literal-proposition stream-literal))
                  1)))
          (when (<= stream-level swept-level)
            (fail-init-check
              stream-literal
              "~%The air stream of ~S is not above its source floor.~%~
               Source:           ~S at level ~S~%~
               Stream elevation: ~S~%~
               Give HAS-ELEVATION an absolute level strictly above the floor."
              drive swept swept-level stream-level)))))))


(define-init-check-helper init-check-wall-stream-screen-stop (drive positions literals)
  "A screen stops every object but an agent or a mine.  A stream crossing a screen may name
   the location in front of the first one with SCREEN-STOP: a location on the stream,
   from its swept location up to that screen.  It may also name none, when the model knows
   nothing a screen would stop can reach the stream; wall-blower's sweep and
   stationary-mine's ride then error if a struck object needs the stop after all.  A
   stream crossing no screen names none.  Checked when both endpoints have coordinates."
  (let* ((swept-point
           (gethash (init-blower-drive-related-location 'has-position drive literals)
                    positions))
         (destination-point
           (gethash (init-blower-drive-related-location 'aimed-at drive literals)
                    positions))
         (stop-literal (init-blower-drive-relation-literal 'screen-stop drive literals))
         (stop (and stop-literal (third (init-literal-proposition stop-literal))))
         (stop-point (and stop (gethash stop positions))))
    (when (and swept-point destination-point)
      (let ((crossing
              (init-stream-first-crossing 'screen-segment> swept-point destination-point
                                          literals)))
        (when (and stop-literal (not crossing))
          (fail-init-check stop-literal "~%The air stream of ~S crosses no screen, but names SCREEN-STOP ~S."
                 drive stop))
        (when (and crossing
                   stop-literal
                   (not (and stop-point
                             (init-stream-point-before-p
                               swept-point destination-point stop-point (second crossing)))))
          (fail-init-check stop-literal "~%SCREEN-STOP ~S of ~S is not on the stream before screen ~S.~%~
                  Stop location: ~S~%~
                  Stream:        ~S to ~S"
                 stop drive (first crossing) stop-point swept-point destination-point))))))


(define-init-check-helper init-check-wall-stream-gate-stop (drive positions literals)
  "A closed gate stops whatever a stream carries.  A stream crossing a gate may name, with
   GATE-STOP, the first gate it crosses and the location in front of it: a location on the
   stream, from its swept location up to that gate.  It may also name none; wall-blower's
   sweep and stationary-mine's ride then error if the gate ever has to stop something.  One
   drive may not name both a SCREEN-STOP and a GATE-STOP, which is not modelled.  The
   geometry is checked when both endpoints have coordinates."
  (let ((stop-literal (init-blower-drive-relation-literal 'gate-stop drive literals))
        (swept-point
          (gethash (init-blower-drive-related-location 'has-position drive literals)
                   positions))
        (destination-point
          (gethash (init-blower-drive-related-location 'aimed-at drive literals)
                   positions)))
    (when stop-literal
      (when (init-blower-drive-relation-literal 'screen-stop drive literals)
        (fail-init-check stop-literal "~%~S names both a SCREEN-STOP and a GATE-STOP, which is not modelled."
               drive))
      (when (and swept-point destination-point)
        (destructuring-bind (gate stop) (cddr (init-literal-proposition stop-literal))
          (let ((crossing (init-stream-first-crossing 'gate-segment> swept-point
                                                      destination-point literals))
                (stop-point (gethash stop positions)))
            (unless (eql gate (first crossing))
              (fail-init-check stop-literal "~%GATE-STOP of ~S names ~S, but the first gate its stream crosses is ~S."
                     drive gate (first crossing)))
            (unless (and stop-point
                         (init-stream-point-before-p
                           swept-point destination-point stop-point (second crossing)))
              (fail-init-check stop-literal "~%GATE-STOP ~S of ~S is not on the stream before gate ~S.~%~
                      Stop location: ~S~%~
                      Stream:        ~S to ~S"
                     stop drive gate stop-point swept-point destination-point))))))))


(define-init-check-helper init-stream-first-crossing
    (relation swept-point destination-point literals)
  "The first screen or gate -- RELATION is SCREEN-SEGMENT> or GATE-SEGMENT> -- the open
   stream line from SWEPT-POINT to DESTINATION-POINT crosses, as (object parameter), the
   parameter measured from 0 at the swept location to 1 at the destination; NIL when it
   crosses none.  A segment's own endpoints count as crossed.
   Exact rational arithmetic."
  (destructuring-bind (x1 y1) swept-point
    (destructuring-bind (x2 y2) destination-point
      (let ((first nil))
        (dolist (literal (positive-init-literals-with-relation relation literals))
          (destructuring-bind (object x3 y3 x4 y4 &rest z)
              (rest (init-literal-proposition literal))
            (declare (ignore z))
            (let* ((dx1 (- x2 x1))
                   (dy1 (- y2 y1))
                   (dx2 (- x4 x3))
                   (dy2 (- y4 y3))
                   (denominator (- (* dx1 dy2) (* dy1 dx2))))
              (unless (zerop denominator)
                (let ((along (/ (- (* (- x3 x1) dy2) (* (- y3 y1) dx2)) denominator))
                      (across (/ (- (* (- x3 x1) dy1) (* (- y3 y1) dx1)) denominator)))
                  (when (and (< 0 along 1)
                             (<= 0 across 1)
                             (or (null first) (< along (second first))))
                    (setf first (list object along))))))))
        first))))


(define-init-check-helper init-stream-point-before-p
    (swept-point destination-point point crossing-parameter)
  "Whether POINT lies on the stream line from SWEPT-POINT to DESTINATION-POINT, from the
   swept location up to, but not at, CROSSING-PARAMETER."
  (destructuring-bind (x1 y1) swept-point
    (destructuring-bind (x2 y2) destination-point
      (destructuring-bind (x y) point
        (let* ((dx (- x2 x1))
               (dy (- y2 y1))
               (parameter (/ (+ (* (- x x1) dx) (* (- y y1) dy)) (+ (* dx dx) (* dy dy)))))
          (and (zerop (- (* (- x x1) dy) (* (- y y1) dx)))
               (<= 0 parameter)
               (< parameter crossing-parameter)))))))
