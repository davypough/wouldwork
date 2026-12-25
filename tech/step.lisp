;;; Filename: step.lisp

;;; Step technology: provide ground-level mounting and dismounting transitions for flush
;;; supports (plates and
;;; gears-mounted fans).  A steppable's top sits exactly at its location's floor elevation,
;;; so stepping involves no elevation change -- that is what distinguishes step transitions
;;; from the jump technology, which handles exclusively elevation-related support changes
;;; (box tops) and authored jump edges.  A fan is steppable only while mounted on gears: a
;;; fan lying on the ground or resting on a box top cannot be stepped on (nor jumped to).
;;; Stepping on a plate depresses it (plate's update-plate-status! derives depression from
;;; support-weighted), so an agent can hold a gate or gears control active with its own
;;; weight;
;;; stepping on a fan whose gears are turning launches the agent to the gears' aimed-at
;;; destination during the ensuing propagation.  A raised floor blower (-height) is not flush,
;;; so it is mounted and left by jumping instead.
;;;
;;; REQUIRES:
;;;   types     : agent, location; plate comes from nested -plate-types; fan,
;;;               floor-blower, and angled-blower are declared optional here
;;;   nested    : -mobility-action (central MOVE action, configuration representation,
;;;               transition registry, support mutation, and propagation);
;;;               -position ((has-position ...)); -height (raised-floor-blower)
;;;   conditional relations:
;;;               mounted-on (fan), guarded by fan  --  owned by -gears-fan.lisp;
;;;               translation removes the guarded reference when the fan type is empty
;;; PROVIDES:
;;;   types     : steppable-object (either pressure-plate toggle-plate fan floor-blower
;;;               angled-blower)
;;;   queries   : step-source-can-mount, step-source-can-dismount,
;;;               steppable-fixture-at, step-configuration-transitions
;;;   provider  : step-configuration-transitions registered with
;;;               -configuration-transition
;;;   relation  : (beam-plate plate) -- static, authored: a beam or sightline passes over the
;;;               plate, so an agent on it may stand in or clear of the beams
;;;   action    : move (from -mobility-action); shift-stance
;;;
;;; Stance (told by D, 2026-12-14): an agent on a plate a beam passes over can stand so as to
;;; block the beam or not while keeping the plate pressed.  It blocks by default; SHIFT-STANCE
;;; toggles -location's STANDING-CLEAR, and leaving the plate ends the stance.  Off the plate
;;; the agent never blocks a beam through the plate's location (-beam-occlusion).

(include-tech -mobility-action)
(include-tech -position)
(include-tech -height)

(in-package :ww)


(define-optional-types fan floor-blower angled-blower)


(define-types
  steppable-object
    (either pressure-plate toggle-plate fan floor-blower angled-blower))


(define-static-relations
  (beam-plate plate))


(define-action shift-stance
  ;; Stand clear of the beams over a marked plate, or back in them; the plate stays pressed.
  1
  (?agent agent)
  (and (bind (on ?agent $plate))
       (plate $plate)
       (beam-plate $plate))
  (">" ?agent "shifts stance on" $plate "to" $stance)
  (assert (if (standing-clear ?agent)
            (do (not (standing-clear ?agent))
                (assign $stance 'in-the-beams))
            (do (standing-clear ?agent)
                (assign $stance 'clear-of-the-beams)))
          (finally (propagate-changes!))))


(define-query step-source-can-mount (?source-place)
  (eql ?source-place 'ground))


(define-query step-source-can-dismount (?source-place)
  (and (not (eql ?source-place 'ground))
       (steppable-object ?source-place)
       (not (raised-floor-blower ?source-place))))


(define-query steppable-fixture-at
    (?fixture steppable-object ?location location)
  ;; A plate or combined floor/angled blower is fixed.  A removable fan is steppable only
  ;; while attached to gears and carrying a floor location; a wall-mounted fan has no
  ;; location and therefore cannot match.
  (or (and (plate ?fixture)
           (has-position ?fixture ?location))
      (and (or (floor-blower ?fixture)
               (angled-blower ?fixture))
           (not (raised-floor-blower ?fixture))
           (has-position ?fixture ?location))
      (and (fan ?fixture)
           (bind (mounted-on ?fixture $gears))
           (has-location ?fixture ?location))))


(define-query step-configuration-transitions (?agent agent ?source-configuration)
  (do (assign $location (first ?source-configuration))
      (assign $source-place (second ?source-configuration))
      (assign $transitions nil)
      (if (step-source-can-mount $source-place)
        (doall (?fixture steppable-object)
          (if (and (steppable-fixture-at ?fixture $location)
                   (cleartop ?fixture ?agent)
                   (support-use-allowed ?agent ?fixture))
            (assign $transitions
                    (cons
                      (list 'step ?source-configuration nil
                            (list $location ?fixture))
                      $transitions)))))
      (if (step-source-can-dismount $source-place)
        (assign $transitions
                (cons
                  (list 'step ?source-configuration nil
                        (list $location 'ground))
                  $transitions)))
      $transitions))


(register-configuration-transition-provider
  'step-configuration-transitions)
