;;; Filename: -threat.lisp

;;; Threat substrate: the shared interface for anything that makes a location lethal to
;;; occupy.  A threat instance (gun today; a future hazard technology joins the same
;;; union) authors the fixed set of locations it endangers via THREATENS; its own
;;; technology is the sole asserter of LETHAL when that threat is currently live -- gun's
;;; update-gun-status! for gun, mirroring how -gate.lisp's OPEN is asserted only by
;;; gate.lisp.  SAFE is the query any relocating action can consult at its own precondition
;;; to exclude an unsafe destination outright -- the walking, stairs, and ladder mobility
;;; providers and support-changing jump transitions all do.  But
;;; a location can also become unsafe with no relocation at all (a threat arming remotely
;;; while an agent already stands where it reaches), and a blower's forced physics has no
;;; precondition to gate in the first place, so ENFORCE-THREAT-SAFETY! is the general
;;; backstop: it runs every propagation pass and marks the whole state inconsistent -- see
;;; ww-planner.lisp's generate-children, which drops any successor carrying that marker --
;;; if any agent's current location isn't safe, however it got there.  This file is
;;; nested unconditionally by gun.lisp, so the backstop is present whenever a threat
;;; exists, regardless of which relocation technologies (walkability, stairs, jump, ladder, the
;;; blowers) the problem also includes -- deliberately breaking the usual role convention
;;; of owning no driver logic, since only a file present under every combination
;;; guarantees the invariant actually holds.  A problem with no threats pays nothing: the
;;; THREAT type is empty, SAFE reduces to T, and the backstop's doall is vacuous.
;;;
;;; A stationary mine (stationary-mine.lisp) is a threat whose danger follows its current
;;; position and the agent's level instead of authored THREATENS facts, so SAFE-FOR-AGENT
;;; also asks MINE-ENDANGERS of every lethal mine.  SAFE tests an agent standing on the
;;; location's own floor -- the level every walking, stairs, ladder, and grounded jump move
;;; arrives at; SAFE-AT-LEVEL tests one arriving at a given level, as a jump onto a top
;;; does; and the backstop passes the agent itself, so its real base decides (an agent on a
;;; box is above a mine's reach).  The backstop
;;; ranges over every agent, recorder ghosts included, so a ghost killed during playback
;;; also makes the state inconsistent.  A walk is also tested on the way: WALK-ROUTE-SAFE
;;; refuses one whose every route passes through a lethal mine's reach
;;; (STATIONARY-MINE-CUTS-WALK).  A THREATENS fact names locations, not routes, so a gun is
;;; still read only where an agent stops.
;;;
;;; REQUIRES:
;;;   types     : agent, location
;;;   functions : inconsistent-state  --  supplied by the planner (ww-planner.lisp), not
;;;               by another technology
;;; PROVIDES:
;;;   types     : threat (either gun stationary-mine)  --  extensible; a future hazard
;;;               technology adds its own leaf type to this either form.  gun and
;;;               stationary-mine are declared optional here.
;;;   relations : (threatens threat location)  --  static; one fact per location a threat
;;;               instance endangers while lethal
;;;               (lethal threat)  --  dynamic; asserted only by each threat technology's
;;;               own status update
;;;   queries   : safe, safe-for-agent, safe-at-level, walk-route-safe
;;;   update    : enforce-threat-safety!  --  the general inconsistent-state backstop
;;;   conditional queries:
;;;               mine-endangers and stationary-mine-cuts-walk (stationary-mine), guarded
;;;               by an exists over stationary-mine -- stationary-mine.lisp is required only
;;;               when the problem declares any mines

(include-tech -propagation)

(in-package :ww)


(define-optional-types gun stationary-mine)


(define-types
  threat (either gun stationary-mine))


(define-static-relations
  (threatens threat location))


(define-dynamic-relations
  (lethal threat))  ;derived; asserted only by each threat technology's own status update


(define-query safe (?location location)
  ;; Safe for an agent arriving on ?location's own floor.
  (safe-at-level ?location nil))


(define-query safe-for-agent (?agent agent ?location location)
  ;; True unless some currently-lethal threat has a THREATENS fact for ?location, or some
  ;; lethal mine reaches ?agent there at its own base.  The base is asked only of a problem
  ;; with mines, which stationary-mine.lisp gives -vertical.
  (not (or (exists (?t threat)
             (and (lethal ?t)
                  (threatens ?t ?location)))
           (exists (?m stationary-mine)
             (and (lethal ?m)
                  (mine-endangers ?m ?location (base ?agent)))))))


(define-query safe-at-level (?location location ?level)
  ;; Safe for an agent arriving at ?location at ?level, as on a box top it jumps to (Differs
  ;; 13 of the technology review); ?level NIL is ?location's own floor.  A THREATENS fact
  ;; holds at every level.
  (not (or (exists (?t threat)
             (and (lethal ?t)
                  (threatens ?t ?location)))
           (exists (?m stationary-mine)
             (and (lethal ?m)
                  (mine-endangers ?m ?location ?level))))))


(define-query walk-route-safe (?source location ?destination location ?clause)
  ;; Whether a walk from ?SOURCE to ?DESTINATION through ?CLAUSE's doors has some route that
  ;; stays out of every lethal mine's reach (Missing 5 of the technology review).  Its two
  ;; ends are SAFE's to test.
  (not (exists (?m stationary-mine)
         (and (lethal ?m)
              (stationary-mine-cuts-walk ?m ?source ?destination ?clause)))))


(define-update enforce-threat-safety! ()
  ;; The general backstop, run every propagation pass: if any agent's current location
  ;; isn't safe -- however it got there, whether by a precondition-gated move or
  ;; configuration transition that somehow still landed unsafely, a blower's
  ;; unconditional physics, or a
  ;; threat arming remotely while the agent already stood in its reach -- the whole state
  ;; is marked inconsistent and dropped from the search.  Even transient exposure during a
  ;; single fixpoint is fatal: nothing here retracts the marker once set.
  (doall (?agent agent)
    (if (and (bind (has-location ?agent $location))
             (not (safe-for-agent ?agent $location)))
      (inconsistent-state))))
