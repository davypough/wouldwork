;;; Filename: -support-occupancy.lisp

;;; Support occupancy substrate: what rests on the top of a support, and whether a
;;; prospective occupant may join it there.  This file owns the support-occupant type
;;; composition and the (on $support-occupant $support) relation.
;;;
;;; A support holds at most one occupant per interaction layer, not at most one occupant.
;;; Ordinarily there is only one layer, so that reduces to the familiar single occupant.
;;; With a recorder running, the live and ghost copies of the world are superimposed --
;;; a live box and a ghost box may stand on the same plate, and START-RECORDER's fork
;;; creates exactly that whenever a live occupant rests on a support both layers share.
;;; ON is therefore NOT bijective: the occupant is the key and the support the value, so
;;; each occupant still rests on at most one support, but a support may carry several
;;; occupants and the reverse direction is a scan rather than an index lookup.
;;; A pedestal is the exception to the one-per-layer rule: its top is a platform holding
;;; any number of occupants of either layer, none contending with another (told by D,
;;; 2026-12-12; leap-of-faith's pedestal1 carries tray1 and the agent at once).
;;;
;;; The two questions a caller can ask are kept apart, because they have different answers
;;; once two layers exist:
;;;   SUPPORT-OCCUPIED  --  is anything at all resting here.  This is the physical
;;;                         question, asked by consequences that do not care whose object
;;;                         it is.
;;;   SUPPORT-WEIGHTED  --  is anything heavy enough to press a plate resting here.  This
;;;                         is the question a plate asks: a ghost's weight presses it as
;;;                         surely as a live one, but an axe is too light to press it at
;;;                         all (told, D, 2026-12-17).
;;;   CLEARTOP          --  may this particular occupant take the top.  This is the
;;;                         manipulation question, asked by every action that mounts,
;;;                         places, lands, or lifts.  Contention is decided by
;;;                         -INTERACTION-POLICY's SUPPORT-OCCUPANCY-CONFLICT-P hook,
;;;                         which -RECORDER-CORE overrides.
;;;
;;; REQUIRES:
;;;   type     : support
;;; PROVIDES:
;;;   types    : support-occupant (either agent box jammer connector fan tray
;;;              stationary-mine axe)
;;;              support (either pressure-plate toggle-plate box fan tray floor-blower
;;;              angled-blower stationary-mine pedestal).  Only a box may rest on a stationary mine
;;;              (CLEARTOP), riding along with it  Gears are not a support: only a fan can occupy them, via
;;;              -gears-fan's (mounted-on ...) attachment rather than (on ...).  A tray is
;;;              a support only while held; on the ground it is inert (see -vertical's
;;;              BASE, which gives a held tray its holder's top and a grounded one its own
;;;              location's level)
;;;   relation : (on $support-occupant $support)  --  the support an occupant rests on,
;;;              absent if it rests on the ground
;;;   nested   : -interaction-policy (neutral support-use-allowed and
;;;              support-occupancy-conflict-p hooks)
;;;   queries  : support-occupied, plate-pressing-occupant, support-weighted, cleartop

(include-tech -plate-types)
(include-tech -interaction-policy)
(include-tech -physical-init-checks)

(in-package :ww)


(define-optional-types box stationary-mine pedestal axe)


(define-types
  support-occupant (either agent box jammer connector fan tray stationary-mine axe)
  support
    (either pressure-plate toggle-plate box fan tray floor-blower angled-blower
            stationary-mine pedestal))  ;fixed floor/angled blowers expose the same flush support surface as a mounted fan


(define-dynamic-relations
  (on support-occupant $support))  ;keyed by occupant: one support each, but a support may carry one occupant per layer (a pedestal any number)


(define-query support-occupied (?support support)
  ;; Physical occupancy, layer-blind.  Read by consequences that respond to weight or
  ;; obstruction rather than to whose object it is.
  (exists (?occupant support-occupant)
    (on ?occupant ?support)))


(define-query plate-pressing-occupant (?occupant support-occupant)
  ;; True when ?occupant is heavy enough to press a plate it rests on.  Every occupant is,
  ;; except an axe, which is too light (told, D, 2026-12-17).
  (not (axe ?occupant)))


(define-query support-weighted (?support support)
  ;; Occupancy by weight, layer-blind.  Read by a plate, which responds to what presses it
  ;; rather than to whose object it is.
  (exists (?occupant support-occupant)
    (and (on ?occupant ?support)
         (plate-pressing-occupant ?occupant))))


(define-query cleartop (?support support ?occupant support-occupant)
  ;; True when ?support's top is available to ?occupant -- nothing already resting there
  ;; contends with it for the same physical space.  ?occupant is the object whose layer
  ;; decides contention: the one arriving, for a mount, a placement, or a landing; the one
  ;; being lifted, for a pickup, since it is same-layer weight on its own top that pins it.
  ;; An object never blocks itself.  A stationary mine's top takes only a box.  A
  ;; pedestal's top takes any number of occupants.
  (and (or (not (stationary-mine ?support))
           (box ?occupant))
       (or (pedestal ?support)
           (not (exists (?other support-occupant)
                  (and (different ?other ?occupant)
                       (on ?other ?support)
                       (support-occupancy-conflict-p ?occupant ?other)))))))
