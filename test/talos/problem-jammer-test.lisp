;;; Filename: problem-jammer-test.lisp

;;; Dedicated jammer regression for the target and support branches not directly
;;; covered by the gun tests.  Four isolated lanes require:
;;;
;;;   1. JAM-TARGET against a gate through LOS-VIA, choosing a plate
;;;      placement so the retained jam both depresses the plate and opens the gate.
;;;   2. JAM-TARGET against wall gears from a distinct visible vantage, resolving
;;;      sight through the gears' HAS-POSITION location and stopping the gears.
;;;   3. JAM-TARGET against floor gears at their exact HAS-POSITION location,
;;;      succeeding without any authored LOS fact and stopping the gears.
;;;   4. PICKUP-JAMMER remotely retrieving a jammer that rests on a plate and
;;;      suppresses wall gears.  Pickup must clear location, support, and jamming;
;;;      propagation must clear the plate and restart the fixed wall blower.
;;;
;;; Three negative probes need no action: an authored JAM-DISALLOWED> triple; a SHIELDED
;;; wall blower at the agent's own location, which JAM-TARGET never offers and which no
;;; initial JAMMING fact may name; and a placed jammer whose only sightline to its jammed
;;; gate runs through a closed gate, so its JAMMING fact persists but the gate stays
;;; closed (a jam acts only in sight); and likewise a placed jammer whose only sightline to
;;; its jammed floor gears runs through that closed gate, so the gears keep turning.  Two
;;; JAM-DOMINATES-PUT probes also need no action:
;;; a dominated jammer at its floor gears' own location, where JAM-TARGET is offered and
;;; PUT-JAMMER therefore is not; and a dominated jammer at a site from which no target is
;;; visible, where PUT-JAMMER stays offered.  Two angled probes, also without actions:
;;; JAM-TARGET is offered against an angled blower in sight, and a placed jammer in sight of
;;; its jammed angled gears keeps them stopped (any blower can be jammed; D, 2026-12-09).
;;;
;;; The first three agents begin holding their dedicated jammers so each positive
;;; targeting branch requires exactly one action.  The lifecycle agent begins
;;; empty-handed and requires exactly one pickup.  The four lanes have disconnected
;;; manipulation topology and exact target assertions, so no action can satisfy
;;; another lane.  Expected minimum path length: four actions, in any order.

(in-package :ww)


(ww-set *problem-name* jammer-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (gate-agent wall-agent floor-agent lifecycle-agent disallowed-agent shielded-agent
         dominated-agent inert-agent angled-agent)
  location (gate-site
            wall-vantage
            wall-gears-site
            floor-site
            lifecycle-agent-site
            lifecycle-gears-site
            disallowed-site
            shielded-site
            sightless-site
            sightless-gears-site
            dominated-site
            inert-site
            angled-vantage
            angled-site
            angled-gears-site)
  jammer (gate-jammer wall-jammer floor-jammer lifecycle-jammer disallowed-jammer
          shielded-jammer sightless-jammer sightless-gears-jammer dominated-jammer
          inert-jammer angled-jammer angled-gears-jammer)
  gate (gate-target sightless-gate blind-gate)
  pressure-plate (gate-plate lifecycle-plate)
  wall-gears (wall-target)
  wall-blower (lifecycle-target shielded-blower)
  floor-gears (floor-target disallowed-gears dominated-gears sightless-gears)
  angled-blower (angled-target)
  angled-gears (angled-gears-target)
  )


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech jammer)
(include-tech gate)
(include-tech -gears-fan)
(include-tech reachability)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Gate target: the only useful successor places GATE-JAMMER on GATE-PLATE.
  (has-location gate-agent gate-site)
  (holding gate-agent gate-jammer)
  (has-position gate-plate gate-site)
  (has-elevation gate-target 2)
  (has-height gate-target 6)
  (los-via gate-site () gate-target)

  ;; Wall gears target: the jammer remains at the distinct vantage and sees the
  ;; gears through their fixed-position location.
  (has-location wall-agent wall-vantage)
  (holding wall-agent wall-jammer)
  (has-position wall-target wall-gears-site)
  (los-via wall-vantage () wall-gears-site)

  ;; Floor gears target: exact placement/fixture location equality is sufficient;
  ;; no LOS fact is authored for this lane.
  (has-location floor-agent floor-site)
  (holding floor-agent floor-jammer)
  (has-position floor-target floor-site)

  ;; Pickup lifecycle: the jammer starts on a plate, actively suppressing the
  ;; uncontrolled fixed wall blower.  The agent can reach across one
  ;; authored empty-barrier edge but never moves.
  (has-location lifecycle-agent lifecycle-agent-site)
  (has-location lifecycle-jammer lifecycle-gears-site)
  (has-position lifecycle-plate lifecycle-gears-site)
  (on lifecycle-jammer lifecycle-plate)
  (jamming lifecycle-jammer lifecycle-target)
  (has-position lifecycle-target lifecycle-gears-site)
  (reach-via lifecycle-agent-site () lifecycle-gears-site)

  ;; Disallowed-pairing negative probe: geometrically and visually legal (placement
  ;; exactly at the gears' own has-position location), but an authored JAM-DISALLOWED>
  ;; fact blocks this exact agent/placement/target triple.
  (has-location disallowed-agent disallowed-site)
  (holding disallowed-agent disallowed-jammer)
  (has-position disallowed-gears disallowed-site)
  (jam-disallowed> disallowed-site disallowed-site disallowed-gears)

  ;; Shielded negative probe: placement at the blower's own has-position location would
  ;; need no sightline, but the blower is SHIELDED, so it stays uncontrolled and turning.
  (has-location shielded-agent shielded-site)
  (holding shielded-agent shielded-jammer)
  (has-position shielded-blower shielded-site)
  (shielded shielded-blower)

  ;; Sightless probe: BLIND-GATE is uncontrolled and unjammed, hence closed, and it is
  ;; the only occluder on the sightline to SIGHTLESS-GATE.
  (has-location sightless-jammer sightless-site)
  (jamming sightless-jammer sightless-gate)
  (los-via sightless-site (blind-gate) sightless-gate)
  ;; The same occluder is the only one on the sightline to SIGHTLESS-GEARS, which are
  ;; uncontrolled and so turn while the jam is out of sight.
  (has-location sightless-gears-jammer sightless-site)
  (has-position sightless-gears sightless-gears-site)
  (jamming sightless-gears-jammer sightless-gears)
  (los-via sightless-site (blind-gate) sightless-gears-site)

  ;; Jam-dominates-put probes: at DOMINATED-SITE the gears' own location makes a jam
  ;; available, so the inert placement is withheld; INERT-SITE sees no target at all.
  (has-location dominated-agent dominated-site)
  (holding dominated-agent dominated-jammer)
  (has-position dominated-gears dominated-site)
  (jam-dominates-put dominated-jammer)
  (has-location inert-agent inert-site)
  (holding inert-agent inert-jammer)
  (jam-dominates-put inert-jammer)

  ;; Angled probes: the agent may jam the running angled blower, and a placed jammer
  ;; already holds the angled gears stopped.
  (has-location angled-agent angled-vantage)
  (holding angled-agent angled-jammer)
  (has-position angled-target angled-site)
  (los-via angled-vantage () angled-site)
  (has-location angled-gears-jammer angled-vantage)
  (has-position angled-gears-target angled-gears-site)
  (jamming angled-gears-jammer angled-gears-target)
  (los-via angled-vantage () angled-gears-site))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION HELPERS ;;;;


(define-query jammer-jams-only
    (?jammer jammer ?intended target)
  (and (jamming ?jammer ?intended)
       (not (exists (?other target)
              (and (different ?other ?intended)
                   (jamming ?jammer ?other))))))


(define-test-helper jammer-action-applicable-p (state action-name args)
  "Whether the installed jammer action accepts ARGS in STATE."
  (let ((action (find action-name *actions* :key #'action.name)))
    (and (member args (get-precondition-args action state) :test #'equal)
         (apply (action.pre-defun-name action) state args))))


(define-test-helper jammer-live-cargo-literals ()
  ;; Four distinct agents may each hold one unlocated jammer.  The remaining live
  ;; jammer is grounded, so every cargo instance has exactly one location source.
  '((has-location gate-agent gate-site)
    (holding gate-agent gate-jammer)
    (has-location wall-agent wall-vantage)
    (holding wall-agent wall-jammer)
    (has-location floor-agent floor-site)
    (holding floor-agent floor-jammer)
    (has-location disallowed-agent disallowed-site)
    (holding disallowed-agent disallowed-jammer)
    (has-location shielded-agent shielded-site)
    (holding shielded-agent shielded-jammer)
    (has-location dominated-agent dominated-site)
    (holding dominated-agent dominated-jammer)
    (has-location inert-agent inert-site)
    (holding inert-agent inert-jammer)
    (has-location angled-agent angled-vantage)
    (holding angled-agent angled-jammer)
    (has-location angled-gears-jammer angled-vantage)
    (has-location sightless-jammer sightless-site)
    (has-location sightless-gears-jammer sightless-site)
    (has-location lifecycle-jammer lifecycle-gears-site)))


(define-test-claim live-cargo-physical-state-validation
  (null
    (validate-init-literals
      (jammer-live-cargo-literals)
      :checks '(cargo-physical-state-init-check)))
  (expect-condition
    (lambda ()
      (validate-init-literals
        (remove '(has-location lifecycle-jammer lifecycle-gears-site)
                (jammer-live-cargo-literals)
                :test #'equal)
        :checks '(cargo-physical-state-init-check)))
    'init-check-failure
    :containing "live cargo no physical state"
    :check 'cargo-physical-state-init-check))


(define-test-claim jammer-positive-initialization-validation
  ;; A placed jammer may actively suppress a drive at the same location.
  (null
    (validate-init-literals
      '((has-location lifecycle-jammer lifecycle-gears-site)
        (has-position lifecycle-target lifecycle-gears-site)
        (jamming lifecycle-jammer lifecycle-target))
      :checks '(jammer-init-check)))
  ;; Point targets require authored physical topology when VISIBILITY is installed.
  (null
    (validate-init-literals
      '((has-location gate-jammer gate-site)
        (jamming gate-jammer gate-target)
        (los-via wall-vantage () gate-target))
      :checks '(jammer-init-check)))
  ;; Held cargo is unlocated and cannot simultaneously be an active jammer.
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((holding gate-agent gate-jammer)
          (jamming gate-jammer gate-target)
          (los-via wall-vantage () gate-target))
        :checks '(jammer-init-check)))
    'init-check-failure
    :containing "JAMMING jammer is held and therefore unlocated"
    :check 'jammer-init-check)
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((jamming gate-jammer gate-target)
          (los-via wall-vantage () gate-target))
        :checks '(jammer-init-check)))
    'init-check-failure
    :containing "JAMMING jammer has no HAS-LOCATION"
    :check 'jammer-init-check)
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((has-location gate-jammer gate-site)
          (jamming gate-jammer gate-target)
          (not (los-via wall-vantage () gate-target)))
        :checks '(jammer-init-check)))
    'init-check-failure
    :containing "JAMMING target has no potential LOS-VIA"
    :check 'jammer-init-check)
  ;; A shielded target cannot start jammed.
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((has-location gate-jammer gate-site)
          (jamming gate-jammer gate-target)
          (los-via wall-vantage () gate-target)
          (shielded gate-target))
        :checks '(jammer-init-check)))
    'init-check-failure
    :containing "JAMMING target is SHIELDED"
    :check 'jammer-init-check))


;;;; CHARACTERIZATION QUERY AND GOAL ;;;;


(define-query jammer-scenarios-valid ()
  (and
    ;; Gate branch and support placement: the plate successor is required, not
    ;; the simultaneously available ground-placement successor.
    (has-location gate-agent gate-site)
    (not (holding gate-agent gate-jammer))
    (has-location gate-jammer gate-site)
    (on gate-jammer gate-plate)
    (support-occupied gate-plate)
    (depressed gate-plate)
    (jammer-jams-only gate-jammer gate-target)
    (open gate-target)
    (= (base gate-target) 2)
    (= (top gate-target) 8)
    (= (jammer-target-elevation gate-target) 5)

    ;; Wall-gears branch: visible from a distinct placement location, then placed
    ;; on bare ground and propagated to the stopped state.
    (has-location wall-agent wall-vantage)
    (not (holding wall-agent wall-jammer))
    (has-location wall-jammer wall-vantage)
    (not (exists (?support support)
           (on wall-jammer ?support)))
    (visible wall-vantage wall-gears-site)
    (= (jammer-target-elevation wall-target)
       (blower-elevation wall-target))
    (jammer-jams-only wall-jammer wall-target)
    (not (turning wall-target))

    ;; Floor-gears exact-location branch succeeds despite having no sightline.
    (has-location floor-agent floor-site)
    (not (holding floor-agent floor-jammer))
    (has-location floor-jammer floor-site)
    (not (exists (?support support)
           (on floor-jammer ?support)))
    (not (potentially-visible floor-site 1 floor-site 1))
    (= (jammer-target-elevation floor-target)
       (blower-elevation floor-target))
    (jammer-jams-only floor-jammer floor-target)
    (not (turning floor-target))

    ;; Pickup clears all three jammer-owned state facts and normal propagation
    ;; restores the target and support-derived state.
    (has-location lifecycle-agent lifecycle-agent-site)
    (holding lifecycle-agent lifecycle-jammer)
    (not (exists (?location location)
           (has-location lifecycle-jammer ?location)))
    (not (exists (?support support)
           (on lifecycle-jammer ?support)))
    (not (exists (?target target)
           (jamming lifecycle-jammer ?target)))
    (not (support-occupied lifecycle-plate))
    (not (depressed lifecycle-plate))
    (turning lifecycle-target)
    (blowing lifecycle-target)

    ;; Important cross-lane absences.
    (not (jamming gate-jammer wall-target))
    (not (jamming wall-jammer floor-target))
    (not (jamming floor-jammer gate-target))

    ;; An otherwise legal target/placement pairing is blocked by an authored
    ;; JAM-DISALLOWED> fact naming this exact agent-location/placement/target triple.
    (has-location disallowed-agent disallowed-site)
    (holding disallowed-agent disallowed-jammer)
    (has-position disallowed-gears disallowed-site)
    (jam-disallowed> disallowed-site disallowed-site disallowed-gears)
    (not (jammer-action-applicable-p
           state 'jam-target '(disallowed-agent disallowed-gears disallowed-site)))

    ;; A shielded target is never offered, even from its own location.
    (holding shielded-agent shielded-jammer)
    (not (jamming shielded-jammer shielded-blower))
    (turning shielded-blower)
    (not (jammer-action-applicable-p
           state 'jam-target '(shielded-agent shielded-blower shielded-site)))

    ;; A jam out of sight persists but does not open its gate.
    (jamming sightless-jammer sightless-gate)
    (not (open blind-gate))
    (not (jammer-sees-target nil sightless-jammer sightless-gate))
    (not (open sightless-gate))
    (jamming sightless-gears-jammer sightless-gears)
    (not (jammer-sees-target nil sightless-gears-jammer sightless-gears))
    (turning sightless-gears)

    ;; A dominated jammer is put inertly only where no jam is offered.
    (holding dominated-agent dominated-jammer)
    (jammer-action-applicable-p
      state 'jam-target '(dominated-agent dominated-gears dominated-site))
    (not (jammer-action-applicable-p
           state 'put-jammer '(dominated-agent dominated-jammer dominated-site)))
    (holding inert-agent inert-jammer)
    (jammer-action-applicable-p
      state 'put-jammer '(inert-agent inert-jammer inert-site))

    ;; Angled blowers and gears can be jammed like any other.
    (turning angled-target)
    (jammer-action-applicable-p
      state 'jam-target '(angled-agent angled-target angled-vantage))
    (= (jammer-target-elevation angled-target)
       (blower-elevation angled-target))
    (jammer-sees-target nil angled-gears-jammer angled-gears-target)
    (not (turning angled-gears-target))))


(define-goal
  (jammer-scenarios-valid))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-action-precondition-mutation jam-target-ignores-disallowed jam-target
  (and (bind (holding ?agent $any-jammer))
       (jammer $any-jammer)
       (not (shielded ?target))
       (bind (has-location ?agent $a-location))
       (reachable ?agent ?location $a-location)
       (jammer-target-visible-at ?agent $a-location (top ?agent) ?target)
       (assign $places
               (placement-options ?agent ?location $any-jammer))
       (assign $visible-places
               (jammer-visible-placement-options
                 ?agent ?location $any-jammer ?target $places))
       (not (null $visible-places)))
  "Drops JAM-TARGET's authored disallowance guard.  The disallowed pairing probe
   must then make this characterization fail.")


(define-action-precondition-mutation jam-target-ignores-shielded jam-target
  (and (bind (holding ?agent $any-jammer))
       (jammer $any-jammer)
       (bind (has-location ?agent $a-location))
       (reachable ?agent ?location $a-location)
       (not (jam-disallowed> $a-location ?location ?target))
       (jammer-target-visible-at ?agent $a-location (top ?agent) ?target)
       (assign $places
               (placement-options ?agent ?location $any-jammer))
       (assign $visible-places
               (jammer-visible-placement-options
                 ?agent ?location $any-jammer ?target $places))
       (not (null $visible-places)))
  "Drops JAM-TARGET's shielded guard.  The shielded probe must then make this
   characterization fail.")


(define-action-precondition-mutation put-jammer-ignores-domination put-jammer
  (and (holding ?agent ?jammer)
       (bind (has-location ?agent $a-location))
       (reachable ?agent ?location $a-location)
       (assign $places (placement-options ?agent ?location ?jammer)))
  "Drops PUT-JAMMER's JAM-DOMINATES-PUT filter.  The dominated probe must then make this
   characterization fail.")


(define-update-mutation gate-update-ignores-sight update-gate-status!
  ()
  (doall (?gate gate)
    (if (or (exists (?j jammer)
              (jamming ?j ?gate))
            (control-on ?gate nil))
      (open ?gate)
      (not (open ?gate))))
  "Drops UPDATE-GATE-STATUS!'s sight test.  SIGHTLESS-GATE then opens on its persisting
   jam and makes this characterization fail.")


(define-update-mutation blower-update-ignores-sight update-blower-status!
  ()
  (do (doall (?drive (either floor-gears wall-gears angled-gears
                              floor-blower wall-blower angled-blower))
        (if (and (control-on ?drive t)
                 (not (exists (?j jammer)
                        (jamming ?j ?drive))))
          (turning ?drive)
          (not (turning ?drive))))
      (doall (?f fan)
        (if (and (bind (mounted-on ?f $gears))
                 (turning $gears))
          (blowing ?f)
          (not (blowing ?f))))
      (doall (?fixed blower)
        (if (turning ?fixed)
          (blowing ?fixed)
          (not (blowing ?fixed)))))
  "Drops UPDATE-BLOWER-STATUS!'s sight test.  SIGHTLESS-GEARS then stop on their
   persisting jam and make this characterization fail.")


(define-update-mutation gate-update-ignores-jamming update-gate-status!
  ()
  (doall (?gate gate)
    (do (assign $control-on nil)
        (if (bind (controls $clauses ?gate $mode))
          (do (assign $any-clause-on
                (ww-loop for $clause in $clauses
                         thereis (ww-loop for $c in $clause
                                          always (energized $c))))
              (if (eql $mode 'normal)
                (assign $control-on $any-clause-on)
                (if (eql $mode 'inverted)
                  (assign $control-on (not $any-clause-on))))))
        (if $control-on
          (open ?gate)
          (not (open ?gate)))))
  "Drops UPDATE-GATE-STATUS!'s jamming override.  GATE-TARGET must then remain
   closed and make this characterization fail.")
