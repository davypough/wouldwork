;;; Filename: wall-blower.lisp

;;; Wall-blower technology: the wall mounting of the shared gears/fan machinery (see
;;; -gears-fan, which owns the types, the mounted-on attachment, aimed-at, control
;;; wiring, the turning/blowing derivation, and the fan actions).  Wall gears are fixed
;;; on a wall of their has-position location -- the location the fan faces and sweeps --
;;; at the stream elevation given by blower-elevation (declared has-elevation or 1).  A
;;; wall-mounted fan hangs with NO has-location, so nothing can stand or rest on it and
;;; it is invisible to step and placement; the agent mounts and dismounts it with
;;; -gears-fan's mount-fan and pickup-fan, reaching to the stream elevation.  A fixed
;;; wall-blower is the complete wall fixture with no separate fan identity.
;;;
;;; While the fan's gears turn in an object's environmental view, its air stream sweeps
;;; the faced location horizontally at the stream elevation: an object standing at
;;; base elevation s is blown iff
;;; s < stream <= top -- the stream must strike its body.  With unit heights, gears at
;;; elevation 1 blow anything standing on the floor, while gears at elevation 2 pass
;;; over the floor and blow only objects standing at elevation 1 (e.g. on a box top).  A
;;; blown object is torn off whatever support it rests on, relocates to the gears'
;;; aimed-at destination (an ordinary ground location -- no hover), and carries its own
;;; stacked riders along; an agent's held cargo travels with it implicitly.  If a clear
;;; plate or floor-mounted fan sits at the destination -- its top exactly at the
;;; destination's own floor elevation, unlike a box's raised top -- the object lands on
;;; it instead of bare ground, so a plate there depresses and a fan there (if its own
;;; gears are turning) launches the object onward in a later propagation pass.  A jamming
;;; jammer or a paired connector stays jamming/paired through the ride: its effect is
;;; re-derived by propagation from the destination, not retracted here.  A fan is a
;;; zero-thickness disc, so a loose fan lying flat sits below every stream and stays
;;; put, and a mounted fan is likewise never blown.
;;; Because the sweep runs during propagation, moving into the faced location at stream
;;; level while the fan blows means immediate transport back out: a blowing wall fan
;;; makes its faced location impossible to occupy at that level, though traffic below
;;; (or above) the stream passes freely.
;;;
;;; Screens (told by D, 2026-12-07, leap-of-faith): a screen stops every object except an
;;; agent and a mine (and a buzzer, once one is modelled).  A drive whose stream crosses a
;;; screen names with SCREEN-STOP the location in front of the first screen it meets.  A
;;; struck object other than an agent ends there instead of at the aimed-at location, and
;;; stays there whether the blower is on or off; its own riders stay with it.  A struck agent
;;; passes on to the aimed-at location, but its held cargo is dropped at the screen stop (a
;;; held tray's riders are unloaded onto the ground there, as in a remote release).  A mine
;;; passes screens; stationary-mine.lisp leaves a box riding it at the screen stop.
;;; SCREEN-STOP is optional: a model that knows nothing a screen would stop can reach the
;;; stream (leap-of-faith) names none, and the sweep errors if a struck object other than
;;; an agent, or an agent holding cargo, is ever carried toward a screen with no stop.
;;;
;;; Gates (told by D, 2026-12-09): a closed gate across the stream stops whatever it is
;;; carrying -- agent, object or mine, cargo and riders included -- in front of the gate.
;;; When the gate opens with the blower still on, the stream carries it on to the end.  A
;;; drive whose stream crosses a gate names the gate and the location in front of it with
;;; GATE-STOP.  Like SCREEN-STOP it is optional: carrying anything toward a closed gate the
;;; drive does not name is an error.  Not modelled: a drive with both a SCREEN-STOP and a
;;; GATE-STOP, or a stream that reaches a second closed gate.
;;;
;;; Places in the stream (Missing 7 of the technology review, 2026-12-11): a running stream
;;; strikes what stands anywhere in its band, not only at the faced location.  Where the
;;; walking is derived from segment geometry, -walkability-coordinates records each
;;; location inside a band with IN-STREAM>; a hand-written spec has only the faced
;;; location and the GATE-STOP.  A struck object goes downstream from where it stands to
;;; the first thing that stops it, as from the faced location: a closed gate's GATE-STOP,
;;; for an object other than an agent a screen's SCREEN-STOP, else the aimed-at location.
;;; One already there stays while that stop holds it; one beyond the gate or screen goes
;;; on to the end.
;;;
;;; Authoring obligations: every drive names its faced/swept location with HAS-POSITION
;;; and its delivery location with AIMED-AT; -gears-fan's shared init check rejects either
;;; missing endpoint.  Coordinate-known endpoints are axis-aligned on one floor level: the
;;; modeled wall stream is horizontal, and its absolute stream elevation must be strictly
;;; above that floor.  Where screen segments are known too, a SCREEN-STOP must lie on the
;;; stream before the first screen it crosses, and a stream crossing none must name none
;;; (-stream-passability-init-checks).  A destination graph may contain a cycle when controls or empty
;;; streams keep it inert.  What must not occur is an active occupant-transport loop through
;;; simultaneously blowing fans -- directly, or indirectly by landing on another blower's
;;; fan.  That state never converges, so propagation's iteration cap marks it inconsistent
;;; and search discards it.  Active acyclic chains (one fan blowing into another's swept
;;; location, or landing on another fan's flush top) are fine and settle within the cap.
;;;
;;; REQUIRES:
;;;   types     : agent, location  --  wall-gears and fan come from nested -gears-fan
;;;   nested    : -propagation (derived-state driver);
;;;               -vertical (base, top, location-elevation);
;;;               -gears-fan (types, mounted-on, aimed-at, turning/blowing,
;;;               blower-elevation, landing-support, land-on-support!,
;;;               update-blower-status!, relocate-stack!, fan actions; nests
;;;               -support-occupancy, -location, -position, -elevation, -controls,
;;;               -placement, -reachability, and -pickup); -stream-passability
;;;               (obstacle-clear's gears branch and the derived air-stream walking
;;;               bands, with stream-width's 3-unit default)
;;;   driver    : the master propagate-consequences! must call
;;;               update-wall-blower-status! after update-blower-status! and any
;;;               recording-side gears derivation
;;;   optional  : stationary-mine -- skipped by the sweep; stationary-mine.lisp moves it,
;;;               and its STATIONARY-MINE-KILLS-BLOWN-AGENT tests a struck agent's ride;
;;;               tray -- a held tray dropped at a screen stop unloads its riders
;;; PROVIDES:
;;;   updates   : update-wall-blower-status!, sweep-occupants-away!,
;;;               carry-on-stream!, drop-held-cargo-at!
;;;   query     : stream-carry-ends-recording -- a carried agent passes a recording barrier
;;;               while a recording is open, which is not modelled: the state is dropped
;;;   provider  : stream-ride-transitions, registered with -configuration-transition: a
;;;               ride in from the stream's side onto the clear plate or fan at its end

(include-tech -propagation)
(include-tech -vertical)
(include-tech -gears-fan)
(include-tech -stream-passability)
(include-tech -configuration-transition)
(include-tech -interaction-policy)

(in-package :ww)


(define-optional-types stationary-mine tray)


(define-update update-wall-blower-status! ()
  ;; Every mounted wall fan offers its sweep.  SWEEP-OCCUPANTS-AWAY! decides separately
  ;; for each occupant whether these gears turn in that object's playback or recording
  ;; view.  This is necessary even when ordinary BLOWING is false: a recorder ghost may
  ;; still see the recording-side fan as active.
  ;; Sweeping removes every struck occupant from that location, so the fixpoint
  ;; terminates for acyclic destination chains.  Change detection is automatic, so an
  ;; unchanged re-assert is silent.
  (doall (?drive (either wall-gears wall-blower))
    (if (blower-present ?drive)
      (sweep-occupants-away! ?drive))))


(define-update sweep-occupants-away! (?drive (either wall-gears wall-blower))
  ;; Blow every occupant of a place in ?drive's stream -- its faced location, its
  ;; GATE-STOP, or any location IN-STREAM> of it -- whose body the stream strikes -- an
  ;; object standing at elevation $standing is blown iff
  ;; $standing < stream <= its TOP -- downstream from where it stands: to the GATE-STOP
  ;; while that gate is closed ahead of it, else to the aimed-at destination, or for an
  ;; object other than an agent to the drive's SCREEN-STOP when a screen lies ahead of it; a
  ;; struck agent's held cargo is dropped at the screen stop before the agent moves on.
  ;; What is already at its stop stays there.  Ahead is read from coordinates; without
  ;; them, the faced location has every stop ahead and the GATE-STOP its gate.  A blown
  ;; object is torn off whatever support it rests on (plate, box, fan) and relocates via
  ;; relocate-stack!, its own stacked riders traveling still stacked; jamming and
  ;; connector-pairing facts persist through the ride, their effects re-derived by
  ;; propagation from the destination.  After relocating, land-on-support! rests the
  ;; object on its destination's landing-support match constrained to the destination's
  ;; own floor elevation (a plate, or a floor-mounted fan) -- a box's raised top never
  ;; matches, so it is never landed on here -- or leaves it on bare ground if none is
  ;; flush; two flush matches of the same kind are an error.  A fan is zero-thickness, so no fan (loose or mounted) is ever struck;
  ;; occupants standing below or above the stream stay put.  A stationary mine is skipped:
  ;; stationary-mine.lisp moves it, owning its ride and return.  An active mine that sees a
  ;; struck agent within range on the way kills it (CARRY-ON-STREAM!).  An armed gun (or other
  ;; threat) at the destination is not this file's concern: -threat's
  ;; enforce-threat-safety! backstop drops the whole resulting state if the sweep lands
  ;; the agent somewhere unsafe, so the physics here stay unconditional.
  (do (bind (has-position ?drive $swept))
      (bind (aimed-at ?drive $destination))
      (assign $stop nil)
      (if (bind (screen-stop ?drive $screened))
        (assign $stop $screened))
      (assign $stopping-gate nil)
      (assign $gate-location nil)
      (if (bind (gate-stop ?drive $gate $in-front))
        (do (assign $stopping-gate $gate)
            (assign $gate-location $in-front)))
      (assign $stream (blower-elevation ?drive))
      (doall (?x support-occupant)
        (if (and (not (fan ?x))  ;a fan is zero-thickness: no stream ever strikes it
                 (not (stationary-mine ?x))  ;a mine's ride is stationary-mine.lisp's
                 (bind (has-location ?x $x-location))
                 (or (eql $x-location $swept)
                     (eql $x-location $gate-location)
                     (and (bind (in-stream> $x-location $band-drive))
                          (eql $band-drive ?drive)))
                 (blower-active-for-object ?x ?drive))
          (do (assign $standing (base ?x))
              (if (and (< $standing $stream)
                       (<= $stream (top ?x)))
                (do (assign $end $destination)
                    (if (and $stopping-gate
                             (not (gate-open-for-object ?x $stopping-gate))
                             (or (eql $x-location $swept)
                                 (eql $x-location $gate-location)))
                      (assign $closed-gate $stopping-gate)
                      (assign $closed-gate
                              (wall-stream-first-closed-gate ?drive $x-location ?x)))
                    (if $closed-gate
                      (if (eql $closed-gate $stopping-gate)
                        (assign $end $gate-location)
                        (error "The stream of ~A carries ~A toward closed gate ~A, but ~A ~
                                names no GATE-STOP for that gate to stop it at."
                               ?drive ?x $closed-gate ?drive))
                      (do (if (and $stop (eql $x-location $swept))
                            (assign $screen $stop)
                            (assign $screen (wall-stream-first-screen ?drive $x-location)))
                          (if $screen
                            (if $stop
                              (if (agent ?x)
                                (drop-held-cargo-at! ?x $stop)
                                (assign $end $stop))
                              (if (or (not (agent ?x))
                                      (bind (holding ?x $cargo)))
                                (error "The stream of ~A carries ~A toward screen ~A, but ~A ~
                                        names no SCREEN-STOP for the screen to stop it at."
                                       ?drive ?x $screen ?drive))))))
                    (if (different $end $x-location)
                      (carry-on-stream! ?x $end)))))))))


(define-query stream-ride-transitions (?agent agent ?source-configuration)
  ;; From the ground, a ride into a running wall stream from its side, onto the clear plate
  ;; or floor fan at its end: an agent riding in lands there as one swept from in front does,
  ;; unless another object is already on it (told by D, 2026-12-10; Differs 19 of the
  ;; technology review).  RIDE-VIA> (-walkability-coordinates) gives the ride's clauses, and
  ;; the first whose gates and screens the agent can pass is the witness.  Walking refuses the
  ;; same arrival on the ground (WALK-INTO-STREAM-END-ALLOWED).  Danger on the way, as on any
  ;; walk, is not tested; -threat's backstop tests the landing.
  (do (assign $transitions nil)
      (if (eql (second ?source-configuration) 'ground)
        (do (bind (has-location ?agent $source))
            (assign $level (location-elevation $source))
            (doall (?destination location)
              (if (bind (ride-via> $source $ride $base ?destination))
                (do (assign $landing (stream-ride-landing ?agent ?destination $level))
                    (assign $found nil)
                    (assign $witness nil)
                    (if $landing
                      (ww-loop for $clause in (traversal-canonical-family $ride)
                               do (if (and (not $found)
                                           (all-clear ?agent $clause))
                                    (do (assign $found t)
                                        (assign $witness $clause)))))
                    (if $found
                      (push (list 'ride ?source-configuration $witness
                                  (list ?destination $landing))
                            $transitions)))))))
      (reverse $transitions)))


(register-configuration-transition-provider 'stream-ride-transitions)


(define-update carry-on-stream! (?object support-occupant ?end location)
  ;; Tear ?OBJECT off whatever it rests on and leave it, with its riders, at ?END, on a
  ;; flush support there or the ground.  An active mine kills an agent it sees within range
  ;; anywhere on the way, not only where the agent lands (Differs 14 of the technology
  ;; review); the mine's own test is stationary-mine.lisp's.  An agent carried through a
  ;; recording barrier while a recording is open would end it there, which is not modelled
  ;; (agreed with D, 2026-12-11): the state is dropped.
  (do (if (and (agent ?object)
               (bind (has-location ?object $start))
               (or (exists (?mine stationary-mine)
                     (stationary-mine-kills-blown-agent ?mine ?object $start ?end))
                   (stream-carry-ends-recording ?object $start ?end)))
        (inconsistent-state))
      (if (bind (on ?object $support))
        (not (on ?object $support)))
      (relocate-stack! ?object ?end)
      (land-on-support! ?object ?end (location-elevation ?end))))


(define-query stream-carry-ends-recording (?agent agent ?start location ?end location)
  ;; Whether a stream carrying ?AGENT straight from ?START to ?END passes a screen whose
  ;; passage by ?AGENT ends an open recording.  NIL without segment geometry.
  (do (assign $barriers nil)
      (ww-loop for $record in (screen-segment-records)
               do (if (passage-ends-recording ?agent (first $record))
                    (push $record $barriers)))
      (and $barriers
           (bind (location-coords> ?start $x1 $y1))
           (bind (location-coords> ?end $x2 $y2))
           (stream-first-segment-crossed $x1 $y1 $x2 $y2 $barriers))))


(define-update drop-held-cargo-at! (?agent agent ?location location)
  ;; A screen stopped ?agent's held cargo while the stream carried the agent on: release it
  ;; at ?location, resting on a flush support there (a plate) or the ground.  A held tray
  ;; goes with its riders, which are then unloaded onto the ground beside it, as in
  ;; place-held-object!'s remote release.
  (if (bind (holding ?agent $held))
    (do (assign $riders nil)
        (if (tray $held)
          (assign $riders (tray-release-riders $held nil)))
        (not (holding ?agent $held))
        (has-location $held ?location)
        (if (tray $held)
          (relocate-tray-and-riders! $held ?location))
        (ww-loop for $entry in $riders
          do (assign $rider (first $entry))
             (not (on $rider $held)))
        (land-on-support! $held ?location (location-elevation ?location)))))
