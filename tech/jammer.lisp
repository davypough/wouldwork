;;; Filename: jammer.lisp

;;; Jammer technology: a carried jammer that, when placed at a location with line of sight
;;; to a target, jams it.  Jamming forces a gate open (gate's update-gate-status!), forces
;;; blower drives stopped (-gears-fan's update-blower-status!), and forces a gun safe (gun's
;;; update-gun-status!) and a stationary mine inactive while it is in the jammer's sight
;;; (stationary-mine's update-stationary-mine-status!) -- the same override with opposite
;;; polarity in each case: a jam always disables the barrier or threat.  A placed jammer is movable cargo: it may rest
;;; on a plate (depressing it) or a clear box top, and picking it up clears both its
;;; jamming and its support.  Put-jammer places it inertly -- no target required --
;;; like put-connector without selections; jam-target is the active variant that also
;;; establishes jamming.  The agent must itself see the target, from its own top where it
;;; stands, as must the jammer from where it goes (told by D, 2026-12-10); only the jammer's
;;; own sight matters afterward.  A SHIELDED target cannot be jammed at all: jam-target never
;;; offers it, and jammer-init-check rejects an initial jam on it, so no JAMMING fact ever
;;; names it (leap-of-faith's wall-blower1, told by D 2026-12-07).  A JAM-DOMINATES-PUT jammer is one a
;;; problem has proved never better left inert than jamming (every achievable jam only helps):
;;; put-jammer then omits each placement from which jam-target would offer a target, keeping
;;; only sightless placements (leap-of-faith reduction R1, D 2026-12-08); the ability stays in
;;; the intended rules.  A JAMMING fact persists while its
;;; jammer is carried on a tray or loses sight of its target, but a jam acts only while the
;;; jammer sees the target (told by D, 2026-12-07): JAMMER-SEES-TARGET is that current-sight
;;; test, read by gate.lisp, -gears-fan (blower drives), gun.lisp and, in the recording view,
;;; -recorder-gate-shadow and -recorder-jamming-shadow.
;;;
;;; REQUIRES (supplied by other techs):
;;;   types     : agent, location; plate comes from nested -plate-types, while jammer
;;;               and box are declared optional here
;;;   nested    : -propagation (propagate-changes!, the master driver this file's effects
;;;               call);
;;;               -vertical (base, top, object-height, location-elevation);
;;;               -gears-fan (blower-elevation and controlled drive state);
;;;               -placement (placement-reachable, placement-options, place-held-object!,
;;;               reach policy, and vertical/support geometry);
;;;               -reachability (identity-default reachable, overridden by reachability);
;;;               -visibility (null-default elevation-visible-for-object interface); -pickup (pickup-clear,
;;;               shared with box and beam-relay); -recorder-fork-registry (jamming fact
;;;               fork); -jammer-init-checks (active placement and topology validation)
;;;               -- all shared via nested include-tech rather than local declaration
;;;   extension : visibility overrides -visibility's null default with authored LOS
;;;   driver    : propagate-changes! (master), nested above rather than assumed from a peer;
;;;               (jamming ...) is consumed by gate's update-gate-status!
;;; PROVIDES:
;;;   types     : jammer, box -- declared optional here
;;;               target (either gate floor-gears wall-gears angled-gears floor-blower
;;;               wall-blower angled-blower gun stationary-mine) -- what a jammer can
;;;               jam, including any blower (told by D, 2026-12-09); connector pairings use beam-relay's terminus instead
;;;   relations : (jamming jammer $target)
;;;               (jam-disallowed> location location target)
;;;               (shielded target) -- a target immune to jamming
;;;               (jam-dominates-put jammer) -- put-jammer only where no jam is offered
;;;   queries   : jammer-target-elevation, jammer-target-visible-from-placement,
;;;               jammer-visible-placement-options, jammer-sees-target,
;;;               jammer-target-visible-at, put-jammer-placement-options
;;;   actions   : pickup-jammer, put-jammer, jam-target

(include-tech -propagation)
(include-tech -vertical)
(include-tech -gears-fan)
(include-tech -placement)
(include-tech -reachability)
(include-tech -visibility)
(include-tech -jammer-init-checks)
(include-tech -pickup)
(include-tech -recorder-fork-registry)

(in-package :ww)


(define-types
  target (either gate floor-gears wall-gears angled-gears floor-blower wall-blower
                 angled-blower gun stationary-mine))  ;what a jammer can jam: a gate, blower drive, gun, or mine; connector pairings use terminus


(define-optional-types
  jammer box floor-gears wall-gears angled-gears floor-blower wall-blower angled-blower
  gun stationary-mine)


(define-dynamic-relations
  (jamming jammer $target))


;; JAMMING's contribution to the recorder's ghost fork, registered here because this file
;; owns the relation.  The target (gate/wall-gears/wall-blower) is never itself mapped.
(register-recorder-fork-clause 'jamming
  '(doall (?live jammer)
     (if (bind (recording-copy> ?live $ghost))
       (if (bind (jamming ?live $target))
         (jamming $ghost $target)))))


(define-static-relations
  (jam-disallowed> location location target)  ;agent location, jammer placement, target; directional
  (shielded target)  ;immune to jamming: never a jam-target choice
  (jam-dominates-put jammer))  ;put-jammer only at placements where jam-target offers no target


(define-query jammer-target-elevation (?target target)
  ;; Point fixtures use their functional elevation, and a mine its top.  A gate's vertical
  ;; midpoint serves only a hand-authored sightline; with coordinates any visible part of the
  ;; gate will do (visibility's GATE-SIGHTLINES>).  Blower targets delegate to the drive's one
  ;; shared working level.
  (if (gate ?target)
    (/ (+ (base ?target) (top ?target)) 2)
    (if (or (gun ?target) (stationary-mine ?target))
      (top ?target)
      (do (or (floor-gears ?target)
              (wall-gears ?target)
              (angled-gears ?target)
              (floor-blower ?target)
              (wall-blower ?target)
              (angled-blower ?target))
          (blower-elevation ?target)))))


(define-query jammer-target-visible-from-placement
    (?view ?location location ?place ?jammer jammer ?target target)
  ;; This is the top at a hypothetical placement, not TOP in the current state: the action
  ;; still holds ?JAMMER while it evaluates its options, so (TOP ?JAMMER) would follow the
  ;; holder instead of ?PLACE.
  (jammer-target-visible-at
    ?view ?location (+ (placement-elevation ?location ?place) (object-height ?jammer))
    ?target))


(define-query jammer-sees-target (?view ?jammer jammer ?target target)
  ;; A placed jammer's current sight of ?TARGET, from its own location and top -- the
  ;; condition under which its JAMMING fact acts.  The NIL view reads ordinary playback
  ;; state; a recording view (a ghost jammer) reads recording-side gates.
  (and (bind (has-location ?jammer $j-location))
       (jammer-target-visible-at ?view $j-location (top ?jammer) ?target)))


(define-query jammer-target-visible-at
    (?view ?location location ?viewer-elevation ?target target)
  ;; Sight from the top of a jammer or agent, at ?VIEWER-ELEVATION over ?LOCATION, to
  ;; ?TARGET's aim point.
  (do (assign $target-elevation (jammer-target-elevation ?target))
      (if (or (gate ?target) (gun ?target))
        (elevation-visible-for-object
          ?view ?location ?viewer-elevation ?target $target-elevation)
        (do (if (stationary-mine ?target)
              (bind (has-location ?target $target-location))
              (bind (has-position ?target $target-location)))
            (or (eql ?location $target-location)
                (elevation-visible-for-object
                  ?view ?location ?viewer-elevation
                  $target-location $target-elevation))))))


(define-query jammer-visible-placement-options
    (?view ?location location ?jammer jammer ?target target ?places)
  ;; Preserve PLACEMENT-OPTIONS' ordering while discarding supports that leave the jammer's
  ;; top sight point too low for this target.
  (do (assign $visible-places nil)
      (ww-loop for $placement-option in ?places
               do (if (jammer-target-visible-from-placement
                        ?view ?location $placement-option ?jammer ?target)
                    (assign $visible-places
                            (cons $placement-option $visible-places))))
      (nreverse $visible-places)))


(define-query put-jammer-placement-options
    (?agent agent ?a-location location ?location location ?jammer jammer)
  ;; Every placement option, unless ?JAMMER is JAM-DOMINATES-PUT: then only the options from
  ;; which JAM-TARGET would offer no target (same shielded, disallowance and sight tests, the
  ;; agent's and the jammer's), since an inert placement where a jam is available is dominated
  ;; by that jam.
  (do (assign $places (placement-options ?agent ?location ?jammer))
      (if (jam-dominates-put ?jammer)
        (do (assign $sightless-places nil)
            (ww-loop for $placement-option in $places
                     do (if (not (exists (?target target)
                                   (and (not (shielded ?target))
                                        (not (jam-disallowed> ?a-location ?location ?target))
                                        (jammer-target-visible-at
                                          ?agent ?a-location (top ?agent) ?target)
                                        (jammer-target-visible-from-placement
                                          ?agent ?location $placement-option ?jammer ?target))))
                          (assign $sightless-places
                                  (cons $placement-option $sightless-places))))
            (nreverse $sightless-places))
        $places)))


(define-action pickup-jammer
  1
  (?agent agent ?jammer jammer)
  (and (bind (has-location ?agent $a-location))
       (bind (has-location ?jammer $jammer-location))
       (pickup-clear ?agent $a-location ?jammer $jammer-location))
  (">" ?agent "picks up" ?jammer "at" $a-location)
  (assert (holding ?agent ?jammer)
          (not (has-location ?jammer $jammer-location))
          (if (bind (jamming ?jammer $any-target))
            (not (jamming ?jammer $any-target)))
          (if (bind (on ?jammer $support))
            (not (on ?jammer $support)))
          (finally (propagate-changes!))))


(define-action put-jammer
  1
  (?agent agent ?jammer jammer ?location location)
  (and (holding ?agent ?jammer)
       (bind (has-location ?agent $a-location))
       (placement-reachable ?agent ?location $a-location)
       (assign $places (put-jammer-placement-options ?agent $a-location ?location ?jammer))
       (not (null $places)))
  (">" ?agent "puts" ?jammer "on" $place "at" ?location "without jamming")
  (ww-loop for $placement-option in $places
           do (assert (assign $place $placement-option)
                      (place-held-object! ?agent ?jammer ?location $placement-option)
                      (finally (propagate-changes!)))))


(define-action jam-target
  1
  (?agent agent ?target target ?location location)
  (and (bind (holding ?agent $any-jammer))
       (jammer $any-jammer)
       (not (shielded ?target))
       (bind (has-location ?agent $a-location))
       (placement-reachable ?agent ?location $a-location)
       (not (jam-disallowed> $a-location ?location ?target))
       (jammer-target-visible-at ?agent $a-location (top ?agent) ?target)
       (assign $places (placement-options ?agent ?location $any-jammer))
       (assign $visible-places
               (jammer-visible-placement-options
                 ?agent ?location $any-jammer ?target $places))
       (not (null $visible-places)))
  (">" ?agent "jams" ?target "with" $any-jammer "at" ?location "on" $place)
  (ww-loop for $placement-option in $visible-places
           do (assert (assign $place $placement-option)
                      (jamming $any-jammer ?target)
                      (place-held-object! ?agent $any-jammer ?location $placement-option)
                      (finally (propagate-changes!)))))
