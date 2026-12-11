;;; Filename: stationary-mine.lisp

;;; Stationary-mine technology: a mine resting on the floor at its anchor, its starting
;;; location, that kills an agent who comes within its detection range along a clear line.
;;; It never moves on its own: only a wall blower's stream carries it, straight to the
;;; stream's aimed-at location, and it returns to its anchor as soon as no stream holds it
;;; away.  Rules told by D (2026-12-07, leap-of-faith stationary-mine1):
;;;
;;;   1. Anchor.  ANCHORED-AT names the location the mine starts at and returns to.  The
;;;      mine's resting place is a pure function of the streams: starting at its anchor,
;;;      an active wall drive facing that location whose stream strikes the mine's body
;;;      carries it on to the drive's aimed-at location, and so on.  The mine rests where
;;;      that chain ends -- the anchor itself once every stream holding it stops.
;;;      UPDATE-STATIONARY-MINE-POSITION! relocates it there and lands it on a clear flush
;;;      support (a plate, whose weight it then presses), so wall-blower's own sweep
;;;      skips mines.  The mine itself passes screens, but a closed gate stops it in front
;;;      (the drive's GATE-STOP, see wall-blower.lisp) until the gate opens (told by D,
;;;      2026-12-09); a gate closing behind it makes no difference.
;;;      A plate holds one object, so a mine blown to a location whose plate is occupied
;;;      rests on the floor there; the moment the plate is vacated the stream pushes the
;;;      mine onto it, before the plate's release can stop the blower.  The update models
;;;      that by moving a mine resting on the floor onto a clear flush support at its own
;;;      location ahead of any ride; the next pass then sees the plate pressed again.  At
;;;      its anchor no stream holds the mine, so it stays on the floor beside a plate there
;;;      (told by D: a mine moves only when blown).
;;;   2. Lethality.  An active mine is LETHAL, a THREAT whose danger follows its current
;;;      position rather than authored THREATENS facts: an agent standing at the mine's own
;;;      level (equal bases) within its range (DETECTION-RANGE, default 5) of its
;;;      location, with a clear line to it, is killed.  An agent at another level -- eg on
;;;      a box at elevation 1 -- is immune.  -threat's SAFE and its backstop read this
;;;      through MINE-ENDANGERS.  A mine is deactivated exactly while a jammer jamming it
;;;      sees its current position, so a mine blown out of the jammer's sight reactivates,
;;;      and deactivates again on returning into sight.  The JAMMING fact itself persists.
;;;   3. The ride.  A mine also kills an agent at its level on the way out or back, if
;;;      anywhere on the ride's straight path it is within range, with a clear line, and no
;;;      jammer jamming it sees it there.  So a jammed mine is deadly on a stretch out of its
;;;      jammers' sight, and harmless again past it (told by D, 2026-12-07).  Outward legs
;;;      follow the chain; a return runs straight from where the mine was to where it now
;;;      rests.
;;;   4. Body.  A mine is one unit high, so a 1 m stream strikes it, and its body blocks a
;;;      beam (BEAM-BLOCKER).  It never blocks walking or another object through its
;;;      location.  Only a box may rest on it (-support-occupancy's CLEARTOP); the box rides
;;;      along with the mine, since a stream striking the mine's body passes under the
;;;      box's base.  A screen stops the box, though (told by D, 2026-12-07): on an outward
;;;      ride, a box riding the mine is left at the SCREEN-STOP of the first drive in the
;;;      chain that has one, and the mine rides on without it.  A drive whose stream
;;;      crosses a screen may name no stop; a box riding into such a stream is an error.
;;;   5. Ghosts.  The recorder does not copy a mine: one real mine serves both recorder
;;;      layers, so a plate it presses is down in the ghost's view too
;;;      (-recorder-plate-shadow's RECORDING-PLATE-OCCUPIED).  During playback it treats a ghost agent exactly as the live agent (told by
;;;      D, 2026-12-07): -threat's backstop and the ride check above range over every agent,
;;;      ghosts included, and a killed ghost makes the state inconsistent, pruning every
;;;      continuation.  The mine's sight is physical, so both checks read gates in ordinary
;;;      playback state (the NIL view), never in the ghost's recording view: a gate the live
;;;      agent has closed since the recording shields the ghost.  The isolated recording
;;;      replay checks the recorded agent's own survival through the same rules.
;;;   6. A blown agent.  An agent that a wall stream carries past an active mine is killed
;;;      if anywhere on the way it is at the mine's level, within range and in clear sight
;;;      (told by D: at rest or passing).  It rides at the level the stream struck it at.
;;;      wall-blower's CARRY-ON-STREAM! asks STATIONARY-MINE-KILLS-BLOWN-AGENT.
;;;
;;; Not modelled: dropping a box onto a mine mid-ride (the ride happens within one step);
;;; a recording-side mine -- in the isolated recording replay, a live jammer still at its
;;; snapshot place keeps jamming the mine after the ghost moves its own copy, and gates
;;; read in playback state may differ there from the recording view (lenient for jamming;
;;; possible only when a live object's standing effect on a gate diverges from its ghost's);
;;; a riding box meeting a screen, or the mine a closed gate, on a return ride; a ride
;;; meeting closed gates in two successive streams;
;;; floor and angled blowers carrying a mine; danger along a walking route between
;;; locations (as for gun, only an agent's location is checked).  Ride sight needs segment
;;; geometry: with none, every line from an agent to the path counts as clear, and a jammer
;;; sees the mine all along a leg whose two ends it sees, and on no other.
;;;
;;; REQUIRES:
;;;   types     : agent, location, jammer (optional here)
;;;   nested    : -propagation (derived-state driver); -threat (threat, lethal, safe);
;;;               -vertical (base, top, object-height, location-elevation);
;;;               -location (has-location); -support-occupancy (on);
;;;               -support-motion (relocate-stack!, land-on-support!);
;;;               -gears-fan (has-position, aimed-at, screen-stop, blower-elevation,
;;;               blower-active-for-object); -visibility (visible-for-object,
;;;               elevation-visible-for-object defaults); -gate (gate-open-for-object);
;;;               -segment-geometry (segment records, boundary-wall, *boundary-wall-height*);
;;;               -beam-los-coordinates (beam-coordinates-segment-intersection-parameters,
;;;               beam-coordinates-boundary-segments; nests -location-coordinates);
;;;               -stream-passability (wall-stream-first-screen and
;;;               wall-stream-first-closed-gate, for a missing screen or gate stop)
;;;   soft      : visibility (the public technology) -- required when a problem has mines;
;;;               the init check rejects a mine problem without it
;;;   conditional relations:
;;;               jamming (jammer), guarded by an exists over jammer
;;; PROVIDES:
;;;   types     : stationary-mine -- declared optional here; its unions live with their
;;;               owners: threat (-threat), target (jammer), mobile-object (-location),
;;;               support-occupant and support (-support-occupancy), beam-blocker
;;;               (-beam-occlusion), heighted-object (-height), vertical-object (-vertical)
;;;   relations : (anchored-at stationary-mine $location) -- static; the starting place
;;;               (detection-range stationary-mine $rational) -- static, optional; default 5
;;;   queries   : mine-endangers -- read by -threat's SAFE-FOR-AGENT;
;;;               stationary-mine-kills-blown-agent -- read by wall-blower's sweep;
;;;               stationary-mine-ride-screen-stop -- where a riding box stays behind
;;;   updates   : update-stationary-mine-status! (lethal), update-stationary-mine-position!
;;;               (the ride, its kills, and the return)

(include-tech -propagation)
(include-tech -threat)
(include-tech -vertical)
(include-tech -location)
(include-tech -support-occupancy)
(include-tech -support-motion)
(include-tech -gears-fan)
(include-tech -visibility)
(include-tech -gate)
(include-tech -segment-geometry)
(include-tech -beam-los-coordinates)
(include-tech -stream-passability)

(in-package :ww)


(define-optional-types stationary-mine jammer wall-gears wall-blower gate box)


(define-static-relations
  (anchored-at stationary-mine $location)
  (detection-range stationary-mine $rational))  ;optional; 5 units unless overridden


(define-derived-relations
  lethal)


(define-init-check stationary-mine-init-check (literals)
  (check-init-stationary-mines literals))


(define-init-check-helper check-init-stationary-mines (literals)
  "Require visibility, location coordinates, and each mine's anchor as its starting place;
   reject THREATENS and RECORDING-COPY> facts naming a mine."
  (when (init-type-instances 'stationary-mine)
    (let ((anchors (init-literal-map 'anchored-at literals 1 2))
          (locations (init-literal-map 'has-location literals 1 2))
          (coordinates (init-literal-map 'location-coords> literals 1 2)))
      (unless (member 'visible-clear *query-names*)
        (fail-init-check nil "~%Stationary mines need the visibility technology.~%~
                A mine's danger follows sightlines; add (include-tech visibility)."))
      (dolist (location (init-type-instances 'location))
        (unless (gethash location coordinates)
          (fail-init-check nil "~%Location ~S has no LOCATION-COORDS>.~%~
                  A mine's range is measured between location coordinates."
                 location)))
      (dolist (mine (init-type-instances 'stationary-mine))
        (let ((anchor (gethash mine anchors)))
          (unless anchor
            (fail-init-check nil "~%Stationary mine ~S has no ANCHORED-AT location." mine))
          (unless (eql (gethash mine locations) anchor)
            (fail-init-check nil "~%Stationary mine ~S starts at ~S, not at its anchor ~S.~%~
                    A mine starts at its anchor."
                   mine (gethash mine locations) anchor))
          (unless (init-location-has-potential-sightline-p anchor literals)
            (fail-init-check nil "~%Stationary mine ~S's anchor ~S has no potential LOS-VIA.~%~
                    Author LOS-VIA facts or segment geometry for the mine's sightlines."
                   mine anchor))))
      (dolist (literal (positive-init-literals-with-relation 'threatens literals))
        (when (init-type-member-p (second (init-literal-proposition literal))
                                  'stationary-mine)
          (fail-init-check literal "~%A stationary mine has a THREATENS fact.~%~
                  Its danger follows its current position, so it authors none.")))
      (dolist (literal (positive-init-literals-with-relation 'recording-copy> literals))
        (when (some (lambda (object) (init-type-member-p object 'stationary-mine))
                    (rest (init-literal-proposition literal)))
          (fail-init-check literal "~%A stationary mine has a RECORDING-COPY>.~%~
                  The recorder does not copy mines."))))))


(define-update update-stationary-mine-status! ()
  ;; lethal <=> no jammer jamming the mine sees its current position.  Re-derived every
  ;; pass, so sight lost to a ride reactivates the mine and sight regained deactivates it.
  (doall (?mine stationary-mine)
    (if (exists (?j jammer)
          (and (jamming ?j ?mine)
               (bind (has-location ?mine $location))
               (stationary-mine-jammer-sees ?j $location (top ?mine))))
      (not (lethal ?mine))
      (lethal ?mine))))


(define-update update-stationary-mine-position! ()
  ;; A mine resting on the floor beside a vacated flush support (a plate another object
  ;; just left) first moves onto it, and rides no further this pass -- but only away from
  ;; its anchor, where a stream holds it: at its anchor nothing pushes it, and a mine moves
  ;; only when blown (Differs 15 of the technology review).  Otherwise move each
  ;; mine to the end of its stream chain when it is not already there: off any support,
  ;; with a box riding on it -- left at the first screen stop of an outward ride -- landing
  ;; on a clear flush support at the destination.  The ride first kills any agent at its
  ;; level exposed to the mine where no jammer sees it.  A chain that loops never settles, so
  ;; its state is inconsistent.
  (doall (?mine stationary-mine)
    (do (bind (has-location ?mine $current))
        (bind (anchored-at ?mine $anchor))
        (assign $vacated nil)
        (if (and (not (bind (on ?mine $resting-support)))
                 (different $current $anchor))
          (assign $vacated (landing-support $current ?mine (location-elevation $current))))
        (if $vacated
          (on ?mine $vacated)
          (do (assign $chain (stationary-mine-chain ?mine))
              (if (null $chain)
                (inconsistent-state)
                (do (assign $chain (stationary-mine-chain-to-closed-gate
                                     ?mine $current $chain))
                    (assign $destination (first (last $chain)))
                    (if (not (eql $current $destination))
                      (do (if (stationary-mine-ride-kills ?mine $current $destination $chain)
                            (inconsistent-state))
                          (if (bind (on ?mine $support))
                            (not (on ?mine $support)))
                          (assign $stop (stationary-mine-ride-screen-stop
                                          ?mine $current $chain))
                          (if $stop
                            (doall (?box box)
                              (if (on ?box ?mine)
                                (do (not (on ?box ?mine))
                                    (relocate-stack! ?box $stop)
                                    (land-on-support! ?box $stop
                                                      (location-elevation $stop))))))
                          (relocate-stack! ?mine $destination)
                          (land-on-support! ?mine $destination
                                            (location-elevation $destination)))))))))))


(define-query mine-endangers (?mine stationary-mine ?location location ?level)
  ;; Whether ?mine, where it is now, reaches an agent at ?location: one at the mine's level
  ;; -- ?level, an agent's base or the top it lands on, or ?location's floor when ?level is
  ;; NIL -- within its range, with a clear line in playback state (the mine's physical
  ;; sight, for a ghost too; see rule 5).  Lethality is the caller's test.
  (do (bind (has-location ?mine $mine-location))
      (bind (location-coords> $mine-location $mx $my))
      (bind (location-coords> ?location $x $y))
      (assign $range (if (bind (detection-range ?mine $override)) $override 5))
      (assign $level (if ?level ?level (location-elevation ?location)))
      (and (= $level (base ?mine))
           (<= (+ (* (- $x $mx) (- $x $mx)) (* (- $y $my) (- $y $my)))
               (* $range $range))
           (or (eql $mine-location ?location)
               (visible-for-object nil ?location $mine-location)))))


(define-query stationary-mine-jammer-sees
    (?jammer jammer ?location location ?elevation)
  ;; A jammer's sight of a mine at ?location, its top at ?elevation: sharing the location, or
  ;; a clear elevation-aware line from the jammer's top.
  (and (bind (has-location ?jammer $j-location))
       (or (eql $j-location ?location)
           (elevation-visible-for-object
             nil $j-location (top ?jammer) ?location ?elevation))))


(define-query stationary-mine-chain (?mine stationary-mine)
  ;; The locations the mine's streams carry it through, anchor first; it rests at the
  ;; last.  NIL when the streams loop.
  (do (bind (anchored-at ?mine $anchor))
      (assign $chain (list $anchor))
      (assign $drive (stationary-mine-striking-drive ?mine $anchor))
      (ww-loop while $drive
               do (bind (aimed-at $drive $next))
                  (if (member $next $chain)
                    (do (assign $chain nil)
                        (assign $drive nil))
                    (do (assign $chain (cons $next $chain))
                        (assign $drive (stationary-mine-striking-drive ?mine $next)))))
      (reverse $chain)))


(define-query stationary-mine-chain-to-closed-gate
    (?mine stationary-mine ?current location ?chain)
  ;; ?CHAIN, ended early at the GATE-STOP of the first drive on it whose gate is closed and
  ;; whose stream has not already carried the mine past that gate, as its being at
  ;; ?CURRENT shows.  A closed gate the drive does not name is an error.
  (do (assign $ridden nil)
      (assign $remaining ?chain)
      (assign $gate-location nil)
      (ww-loop while (and (rest $remaining) (null $gate-location))
               do (assign $drive (stationary-mine-striking-drive ?mine (first $remaining)))
                  (assign $ridden (cons (first $remaining) $ridden))
                  (if (not (member ?current (rest $remaining)))
                    (if (and (bind (gate-stop $drive $gate $in-front))
                             (not (gate-open-for-object ?mine $gate)))
                      (assign $gate-location $in-front)
                      (do (assign $closed-gate (wall-stream-first-closed-gate $drive ?mine))
                          (if $closed-gate
                            (error "~A meets closed gate ~A in the stream of ~A, which names ~
                                    no GATE-STOP for it."
                                   ?mine $closed-gate $drive)))))
                  (assign $remaining (rest $remaining)))
      (if $gate-location
        (reverse (cons $gate-location $ridden))
        ?chain)))


(define-query stationary-mine-ride-screen-stop
    (?mine stationary-mine ?current location ?chain)
  ;; The SCREEN-STOP of the first drive on the mine's outward ride from ?CURRENT along
  ;; ?CHAIN, where a box riding the mine stays behind.  NIL when no drive on the way has
  ;; one, and on a return ride (?CURRENT off the chain), which is not modelled.  A drive
  ;; on the way whose stream crosses a screen but names no stop is an error while a box
  ;; rides the mine.
  (do (assign $stop nil)
      (assign $from (member ?current ?chain))
      (ww-loop while (and (rest $from) (null $stop))
               do (assign $drive (stationary-mine-striking-drive ?mine (first $from)))
                  (if (bind (screen-stop $drive $screened))
                    (assign $stop $screened)
                    (if (exists (?box box)
                          (on ?box ?mine))
                      (do (assign $screen (wall-stream-first-screen $drive))
                          (if $screen
                            (error "A box riding ~A meets screen ~A in the stream of ~A, ~
                                    which names no SCREEN-STOP."
                                   ?mine $screen $drive)))))
                  (assign $from (rest $from)))
      $stop))


(define-query stationary-mine-striking-drive (?mine stationary-mine ?location location)
  ;; The active wall drive facing ?location whose stream strikes the mine standing on that
  ;; location's floor: floor < stream <= floor + mine height.  NIL if none; two are an
  ;; error, since the model cannot say which one carries it.
  (do (assign $floor (location-elevation ?location))
      (assign $drives nil)
      (doall (?drive (either wall-gears wall-blower))
        (if (and (bind (has-position ?drive $swept))
                 (eql $swept ?location)
                 (blower-active-for-object ?mine ?drive)
                 (< $floor (blower-elevation ?drive))
                 (<= (blower-elevation ?drive) (+ $floor (object-height ?mine))))
          (push ?drive $drives)))
      (if (rest $drives)
        (error "Ambiguous streams for ~S at ~S: ~S" ?mine ?location $drives))
      (first $drives)))


;;;; THE RIDE'S KILLS ;;;;


(define-query stationary-mine-ride-kills
    (?mine stationary-mine ?current location ?destination location ?chain)
  ;; Whether the ride kills an agent, live or ghost (rule 3).  Outward legs follow ?CHAIN
  ;; from ?CURRENT; a return runs straight from ?CURRENT to ?DESTINATION.
  (do (assign $route (member ?current ?chain))
      (if (null $route)
        (assign $route (list ?current ?destination)))
      (assign $blockers (stationary-mine-sight-blockers))
      (ww-loop for ($start $end) on $route
               while $end
               thereis (stationary-mine-leg-kills ?mine $start $end $blockers))))


(define-query stationary-mine-leg-kills
    (?mine stationary-mine ?start location ?end location ?blockers)
  ;; Whether an agent at the mine's level is somewhere on this leg of the ride within the
  ;; mine's range and sight, where no jammer jamming the mine sees it.
  (do (bind (location-coords> ?start $x1 $y1))
      (bind (location-coords> ?end $x2 $y2))
      (assign $leg (list $x1 $y1 $x2 $y2))
      (assign $range (if (bind (detection-range ?mine $override)) $override 5))
      (assign $jammers-hidden nil)
      (doall (?jammer jammer)
        (if (and (jamming ?jammer ?mine)
                 (bind (has-location ?jammer $j-location)))
          (do (assign $spans (stationary-mine-jammer-hidden-spans
                               ?jammer ?mine ?start ?end $leg ?blockers))
              (push $spans $jammers-hidden))))
      (exists (?agent agent)
        (and (= (base ?agent) (base ?mine))
             (bind (has-location ?agent $a-location))
             (bind (location-coords> $a-location $ax $ay))
             (stationary-mine-leg-dangerous-p
               $ax $ay $leg $range
               (stationary-mine-hidden-spans $ax $ay nil $leg nil ?blockers)
               $jammers-hidden)))))


(define-query stationary-mine-kills-blown-agent
    (?mine stationary-mine ?agent agent ?start location ?end location)
  ;; Whether ?mine, where it rests, kills ?agent as a wall stream carries it straight from
  ;; ?START to ?END (rule 6): the agent rides at the level it was struck at, and dies if at
  ;; that level the mine is active and somewhere on the way within range with a clear line.
  ;; Active is asked here rather than read from LETHAL, which a later update re-derives.
  ;; Sight as for the mine's own ride, in playback state.
  (do (bind (has-location ?mine $mine-location))
      (bind (location-coords> $mine-location $mx $my))
      (bind (location-coords> ?start $x1 $y1))
      (bind (location-coords> ?end $x2 $y2))
      (assign $leg (list $x1 $y1 $x2 $y2))
      (assign $range (if (bind (detection-range ?mine $override)) $override 5))
      (and (= (base ?agent) (base ?mine))
           (not (exists (?jammer jammer)
                  (and (jamming ?jammer ?mine)
                       (stationary-mine-jammer-sees ?jammer $mine-location (top ?mine)))))
           (stationary-mine-leg-dangerous-p
             $mx $my $leg $range
             (stationary-mine-hidden-spans $mx $my nil $leg nil (stationary-mine-sight-blockers))
             nil))))


(define-query stationary-mine-jammer-hidden-spans
    (?jammer jammer ?mine stationary-mine ?start location ?end location ?leg ?blockers)
  ;; The stretches of ?LEG, as fractions of its length, where ?jammer does not see the mine.
  ;; Hand-authored sightlines say nothing of points along the way: there, a jammer that sees
  ;; both ends sees the whole leg, and any other none of it.
  (if (or (wall-segment-records)
          (edge-segment-records)
          (bind (boundary-wall $points)))
    (do (bind (has-location ?jammer $j-location))
        (bind (location-coords> $j-location $x $y))
        (stationary-mine-hidden-spans $x $y (top ?jammer) ?leg (top ?mine) ?blockers))
    (if (and (stationary-mine-jammer-sees ?jammer ?start (top ?mine))
             (stationary-mine-jammer-sees ?jammer ?end (top ?mine)))
      nil
      (list (list 0 1)))))


(define-query stationary-mine-sight-blockers ()
  ;; (x1 y1 x2 y2 base top) of each segment that stops a mine's sight, or a jammer's of it, in
  ;; playback state: walls, edges, the boundary polygon, and closed gates.  Windows and
  ;; screens pass.
  (do (assign $blockers nil)
      (ww-loop for $record in (append (wall-segment-records) (edge-segment-records))
               do (assign $base (base (first $record)))
                  (assign $top (top (first $record)))
                  (push (append (rest $record) (list $base $top)) $blockers))
      (if (bind (boundary-wall $points))
        (ww-loop for $record in (beam-coordinates-boundary-segments $points)
                 do (push (append (rest $record) (list 0 *boundary-wall-height*))
                          $blockers)))
      (doall (?gate gate)
        (if (and (bind (gate-segment> ?gate $gx1 $gy1 $gx2 $gy2 $gz))
                 (not (gate-open-for-object nil ?gate)))
          (do (assign $base (base ?gate))
              (assign $top (top ?gate))
              (push (list $gx1 $gy1 $gx2 $gy2 $base $top) $blockers))))
      $blockers))


(defun stationary-mine-leg-dangerous-p (x y leg range agent-hidden jammers-hidden)
  "Whether a mine riding LEG (x1 y1 x2 y2) kills an agent at (X Y): somewhere on it the mine
   is within RANGE and lies in no span of AGENT-HIDDEN, where the agent is out of its sight,
   but in a span of every element of JAMMERS-HIDDEN, one list of spans for each jammer
   jamming it.  A span (from to) is a stretch of LEG in fractions of its length."
  (loop for (from to)
          on (sort (remove-duplicates
                     (list* 0 1 (append (apply #'append agent-hidden)
                                        (apply #'append (apply #'append jammers-hidden)))))
                   #'<)
        while to
        thereis (let ((middle (/ (+ from to) 2)))
                  (and (notany (lambda (span)
                                 (< (first span) middle (second span)))
                               agent-hidden)
                       (every (lambda (spans)
                                (some (lambda (span)
                                        (< (first span) middle (second span)))
                                      spans))
                              jammers-hidden)
                       (stationary-mine-stretch-in-range-p x y leg from to range)))))


(defun stationary-mine-stretch-in-range-p (x y leg from to range)
  "Whether the stretch of LEG between fractions FROM and TO comes within RANGE of (X Y)."
  (destructuring-bind (x1 y1 x2 y2) leg
    (let* ((dx (- x2 x1))
           (dy (- y2 y1))
           (nearest (max from
                         (min to
                              (/ (+ (* (- x x1) dx) (* (- y y1) dy))
                                 (+ (* dx dx) (* dy dy))))))
           (ex (- (+ x1 (* nearest dx)) x))
           (ey (- (+ y1 (* nearest dy)) y)))
      (<= (+ (* ex ex) (* ey ey)) (* range range)))))


(defun stationary-mine-hidden-spans (x y z leg mine-top blockers)
  "The spans of LEG where one of BLOCKERS (x1 y1 x2 y2 base top) hides a mine, its top at
   MINE-TOP, from a viewer Z high at (X Y).  With Z nil, a blocker hides at any height.
   Whether a given blocker hides the mine can change only at its cuts, so the middle of each
   span between them decides for the whole of it.  Exact rational arithmetic."
  (loop for blocker in blockers
        append (loop for (from to)
                       on (stationary-mine-sight-cuts x y z leg mine-top blocker)
                     while to
                     when (stationary-mine-hidden-at-p
                            x y z leg mine-top blocker (/ (+ from to) 2))
                       collect (list from to))))


(defun stationary-mine-sight-cuts (x y z leg mine-top blocker)
  "The fractions of LEG, in order and with 0 and 1, where BLOCKER may start or stop hiding
   the mine: where the line from the viewer passes an end of BLOCKER, and where it meets
   BLOCKER at the mine itself or at BLOCKER's base or top.  A line of sight from Z to
   MINE-TOP is level with the base or top a fixed fraction of the way along, so it meets
   BLOCKER there when the mine is on BLOCKER scaled up from the viewer by that fraction."
  (destructuring-bind (x1 y1 x2 y2 base top) blocker
    (let* ((level-fractions
             (when (and z (/= z mine-top))
               (list (/ (- base z) (- mine-top z))
                     (/ (- top z) (- mine-top z)))))
           (lines
             (list* (list x y x1 y1)
                    (list x y x2 y2)
                    (loop for fraction in (cons 1 level-fractions)
                          when (plusp fraction)
                            collect (list (+ x (/ (- x1 x) fraction))
                                          (+ y (/ (- y1 y) fraction))
                                          (+ x (/ (- x2 x) fraction))
                                          (+ y (/ (- y2 y) fraction)))))))
      (sort (remove-duplicates
              (list* 0 1
                     (loop for line in lines
                           for cut = (apply #'beam-coordinates-segment-intersection-parameters
                                            (append leg line))
                           when (and cut (< 0 cut 1))
                             collect cut)))
            #'<))))


(defun stationary-mine-hidden-at-p (x y z leg mine-top blocker fraction)
  "Whether BLOCKER, its ends included, hides a mine that is FRACTION of the way along LEG."
  (destructuring-bind (leg-x1 leg-y1 leg-x2 leg-y2) leg
    (destructuring-bind (x1 y1 x2 y2 base top) blocker
      (multiple-value-bind (along across)
          (beam-coordinates-segment-intersection-parameters
            x y
            (+ leg-x1 (* fraction (- leg-x2 leg-x1)))
            (+ leg-y1 (* fraction (- leg-y2 leg-y1)))
            x1 y1 x2 y2)
        (and along
             (< 0 along 1)
             (<= 0 across 1)
             (or (null z)
                 (<= base (+ z (* along (- mine-top z))) top)))))))
