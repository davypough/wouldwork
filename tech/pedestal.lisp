;;; Filename: pedestal.lisp

;;; Pedestal technology: a fixed, box-like support.  A pedestal stands at its HAS-POSITION
;;; location, one unit high unless HAS-HEIGHT overrides it, and is never picked up, moved,
;;; or blown.  Everything else follows from the roles it joins, so this file owns only the
;;; leaf type and its authoring check:
;;;   - jump.lisp's JUMP-LANDING-SUPPORT: the agent jumps onto its top from its own or a
;;;     neighbouring location, and down again, within the same *vertical-reach-limit* bounds
;;;     as a box top or an edge jump;
;;;   - -support-occupancy's SUPPORT, found by -support-motion's PHYSICAL-SUPPORTS-AT: any
;;;     object may be put on its top within placement reach and picked up from there (in
;;;     leap-of-faith tray1 rests on pedestal1), and settling or landing sees its top.
;;;     Unlike a box top, the top is a platform holding any number of occupants at once:
;;;     CLEARTOP never refuses a pedestal, and an agent standing on one that sets an object
;;;     down there stays on it (told by D, 2026-12-12: the agent jumps onto pedestal1 with
;;;     tray1 still on it);
;;;   - -beam-occlusion's BEAM-BLOCKER: its body blocks a beam passing its location below
;;;     its top;
;;;   - -position's FIXED-POSITION-OBJECT, -height's HEIGHTED-OBJECT, and -vertical's
;;;     VERTICAL-OBJECT (height 1, vertical axis).
;;; It never blocks walking through its location: the agent walks round it, as round a box.
;;; Terrain with its own level (a raised area beside a lower one) is modelled with edges
;;; instead; a pedestal is an object at one location.
;;;
;;; REQUIRES:
;;;   nested    : -position (has-position); -vertical (vertical-object, top);
;;;               -support-occupancy (support)
;;; PROVIDES:
;;;   types     : pedestal -- declared optional here; its unions live with their owners
;;;   init check: pedestal-init-check -- every pedestal has a HAS-POSITION location and no
;;;               HAS-LOCATION

(include-tech -position)
(include-tech -vertical)
(include-tech -support-occupancy)

(in-package :ww)


(define-optional-types pedestal)


(define-init-check pedestal-init-check (literals)
  (check-init-pedestal-positions literals))


(define-init-check-helper check-init-pedestal-positions (literals)
  "Require each pedestal to be positioned with HAS-POSITION, never located with HAS-LOCATION."
  (let ((positions (init-literal-map 'has-position literals 1 2)))
    (dolist (pedestal (init-type-instances 'pedestal))
      (unless (gethash pedestal positions)
        (fail-init-check nil "~%Pedestal ~S has no HAS-POSITION location." pedestal)))
    (dolist (literal (positive-init-literals-with-relation 'has-location literals))
      (when (init-type-member-p (second (init-literal-proposition literal)) 'pedestal)
        (fail-init-check literal "~%A pedestal has a HAS-LOCATION fact.~%~
                A pedestal is fixed: give its place with HAS-POSITION.")))))
