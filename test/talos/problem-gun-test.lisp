;;; Filename: problem-gun-test.lisp

;;; Gun regression covering threat safety, controls, multiple threats, and jammer lifecycle.
;;; gun1 is an uncontrolled point fixture, positioned via LOS rather than HAS-POSITION, and
;;; threatens watched on the only walking route from start to goal.  The agent must pick up
;;; jammer1, jam gun1 from start, cross watched while it is safe, then remotely pick the
;;; jammer back up from goal.  That last pickup clears the jam and rearms gun1; the final
;;; characterization checks that watched is again unsafe and absent from mobility-locations,
;;; so a broken threat-safety filter cannot pass merely by producing a shorter move.
;;; Uncontrolled guns default on, matching the default turning behavior of -gears-fan.
;;;
;;; Independent zero-action scenarios verify normal and inverted plate control in both
;;; states, plus a shared location threatened by two guns: jamming one does not make the
;;; location safe while the other remains lethal.  The goal also invokes JAM-TARGET's
;;; installed precondition directly.  It requires an allowed clear sightline to be
;;; applicable, while rejecting both a visible JAM-DISALLOWED> placement and a structural
;;; sightline blocked by a closed gate.  A zero-action sightless probe: jammer3 jams gun8
;;; from blocked-site, whose only sightline runs through the closed gate1, so the JAMMING
;;; fact persists but gun8 stays lethal (a jam acts only in sight).
;;;
;;; Expected minimum solution (4 steps): pickup-jammer jammer1; jam-target gun1 at start;
;;; move start->goal through watched; pickup-jammer jammer1 remotely from start.


(in-package :ww)


(ww-set *problem-name* gun-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 4)

(setf *expected-min-length* 4)


;;;; TYPES ;;;;


(define-types
  agent (agent1)
  location (start watched goal disallowed-site blocked-site
            controls-site normal-clear-zone normal-down-zone
            inverted-clear-zone inverted-down-zone shared-zone jammed-site)
  jammer (jammer1 jammer2 jammer3)
  gun (gun1 gun2 gun3 gun4 gun5 gun6 gun7 gun8)
  gate (gate1)
  pressure-plate (plate1 plate2 plate3 plate4)
  box (weight1 weight2)
)


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech plate)
(include-tech gun)
(include-tech jammer)
(include-tech walkability)
(include-tech reachability)
(include-tech visibility)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Lifecycle scenario: jammer1 starts with the agent; jammer2 keeps gun2 disabled
  ;; throughout the independent multiple-threat scenario.
  (has-location agent1 start)
  (has-location jammer1 start)
  (has-location jammer2 jammed-site)
  (jamming jammer2 gun2)
  (los-via jammed-site () gun2)  ;a jam acts only while its jammer sees the gun

  ;; Sightless probe: gate1 is closed and the only occluder between blocked-site and gun8.
  (has-location jammer3 blocked-site)
  (jamming jammer3 gun8)
  (los-via blocked-site (gate1) gun8)

  ;; Jam-target sightlines.  gun1 and gun2 have clear authored LOS.  gun3 has structural
  ;; LOS from blocked-site, but its sole occluder gate is closed.
  (los-via start () gun1)
  (los-via disallowed-site () gun2)
  (los-via blocked-site (gate1) gun3)
  (jam-disallowed> goal disallowed-site gun2)
  ;; The agent, at goal, sees all three guns, so each verdict rests on the placement alone.
  (los-via goal () gun1)
  (los-via goal () gun2)
  (los-via goal () gun3)

  ;; Uncontrolled and controlled kill zones.  gun1 deliberately threatens two
  ;; locations, and gun2 and gun3 deliberately overlap at one location.
  (threatens gun1 watched)
  (threatens gun1 controls-site)
  (threatens gun2 shared-zone)
  (threatens gun3 shared-zone)
  (threatens gun4 normal-clear-zone)
  (threatens gun5 normal-down-zone)
  (threatens gun6 inverted-clear-zone)
  (threatens gun7 inverted-down-zone)

  ;; The lifecycle's walking route and the final-state reach edges used to retrieve
  ;; jammer1 and evaluate the three jam-target placements.
  (traverse-via start () watched)
  (traverse-via watched () goal)
  (reach-via goal () start)
  (reach-via goal () disallowed-site)
  (reach-via goal () blocked-site)

  ;; Four independent control cases: clear/depressed for both normal and inverted modes.
  (has-position plate1 controls-site)
  (has-position plate2 controls-site)
  (has-position plate3 controls-site)
  (has-position plate4 controls-site)
  (has-location weight1 controls-site)
  (has-location weight2 controls-site)
  (on weight1 plate2)
  (on weight2 plate4)
  (controls ((plate1)) gun4 normal)
  (controls ((plate2)) gun5 normal)
  (controls ((plate3)) gun6 inverted)
  (controls ((plate4)) gun7 inverted)
)


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!))
)


;;;; CHARACTERIZATION QUERY AND GOAL ;;;;


(define-test-helper jam-target-applicable-p (state agent target location)
  "Whether the installed JAM-TARGET action accepts this exact parameter tuple in STATE."
  (let* ((action (find 'jam-target *actions* :key #'action.name))
         (args (list agent target location)))
    (and (member args (get-precondition-args action state) :test #'equal)
         (apply (action.pre-defun-name action) state args))))


(define-query gun-scenarios-valid ()
  (and
    ;; jammer1 has completed the jam/cross/retrieve lifecycle, leaving gun1 rearmed.
    (has-location agent1 goal)
    (holding agent1 jammer1)
    (lethal gun1)
    (threatens gun1 watched)
    (threatens gun1 controls-site)
    (not (jamming jammer1 gun1))
    (not (safe watched))
    (not (member 'watched (mobility-locations agent1 goal)))

    ;; The real action precondition accepts the allowed placement and rejects the two
    ;; distinct negative cases: policy-disallowed and closed-gate-blocked.
    (jam-target-applicable-p state 'agent1 'gun1 'start)
    (visible disallowed-site gun2)
    (jam-disallowed> goal disallowed-site gun2)
    (not (jam-target-applicable-p state 'agent1 'gun2 'disallowed-site))
    (potentially-visible blocked-site 1 gun3 1)
    (not (visible blocked-site gun3))
    (not (jam-target-applicable-p state 'agent1 'gun3 'blocked-site))

    ;; Normal control follows plate state; inverted control negates it.
    (not (depressed plate1))
    (not (lethal gun4))
    (safe normal-clear-zone)
    (depressed plate2)
    (lethal gun5)
    (not (safe normal-down-zone))
    (not (depressed plate3))
    (lethal gun6)
    (not (safe inverted-clear-zone))
    (depressed plate4)
    (not (lethal gun7))
    (safe inverted-down-zone)

    ;; One jammed threat does not make a shared zone safe while another gun is live.
    (jamming jammer2 gun2)
    (not (lethal gun2))
    (lethal gun3)
    (not (safe shared-zone))

    ;; A jam out of sight persists but does not disarm its gun.
    (jamming jammer3 gun8)
    (not (jammer-sees-target nil jammer3 gun8))
    (lethal gun8)))


(define-goal
  (gun-scenarios-valid))


;;;; MUTATION CHARACTERIZATION ;;;;


(define-update-mutation gun-update-ignores-sight update-gun-status!
  ()
  (doall (?gun gun)
    (if (and (control-on ?gun t)
             (not (exists (?j jammer)
                    (jamming ?j ?gun))))
      (lethal ?gun)
      (not (lethal ?gun))))
  "Drops UPDATE-GUN-STATUS!'s sight test.  GUN8 then turns safe on its persisting jam
   and makes this characterization fail.")


(define-update-mutation gun-update-ignores-jamming update-gun-status!
  ()
  (doall (?gun gun)
    (do (assign $control-on t)
        (if (bind (controls $clauses ?gun $mode))
          (do (assign $any-clause-on
                (ww-loop for $clause in $clauses
                         thereis (ww-loop for $c in $clause
                                          always (energized $c))))
              (if (eql $mode 'normal)
                (assign $control-on $any-clause-on)
                (if (eql $mode 'inverted)
                  (assign $control-on (not $any-clause-on))))))
        (if $control-on
          (lethal ?gun)
          (not (lethal ?gun)))))
  "Drops UPDATE-GUN-STATUS!'s not-jammed override.  GUN1 must then remain lethal
   throughout and make this characterization fail.")
