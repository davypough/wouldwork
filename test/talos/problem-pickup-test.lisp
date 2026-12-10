;;; Filename: problem-pickup-test.lisp

;;; Dedicated zero-action regression for the shared -pickup role.  Independent
;;; characterization fixtures exercise all three PICKUP-CLEAR gates:
;;;
;;;   1. Empty-handed identity pickup and authored-edge pickup for box, jammer,
;;;      and connector cargo.
;;;   2. Inclusive pickup reach of 3/2 above and one unit below an explicitly height-two
;;;      agent, with rejection beyond either boundary (above, at two units, the top of two
;;;      stacked boxes).  At 3/2 above, the agent may pick up but not set down.
;;;   3. A vertically valid but disconnected connector, rejected only by reachability.
;;;   4. A colocated, vertically valid connector rejected only because its agent
;;;      already holds another object.
;;;   5. A jammer 3/2 up on a held tray, refused to an agent on the ground and allowed to
;;;      one standing on a box.
;;;   6. A box with an agent on it accepted by PICKUP-CLEAR, because refusing it is the
;;;      public PICKUP-BOX action's additional policy rather than part of this role.
;;;
;;; Every query call uses the object's authored HAS-LOCATION fact and the agent's
;;; authored location.  The goal directly characterizes the unchanged initial state;
;;; no pickup action is involved because query eligibility itself is under test.
;;; Expected minimum path length: zero.

(in-package :ww)


(ww-set *problem-name* pickup-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 1)

(setf *expected-min-length* 0)


;;;; TYPES ;;;;


(define-types
  agent (boundary-agent holding-agent occupancy-agent box-rider
         tray-bearer ground-agent raised-agent)
  location (boundary-origin upper-site highest-site lower-site same-level-site
            too-high-site too-low-site disconnected-site
            holding-site occupied-site tray-site)
  box (identity-box upper-box highest-box too-high-box held-box occupied-box step-box)
  tray (held-tray)
  jammer (lower-jammer too-low-jammer tray-jammer)
  connector (same-level-connector disconnected-connector available-connector))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech -pickup)
(include-tech reachability)


;;;; INITIALIZATION ;;;;


(define-init
  ;; Boundary matrix: the height-two agent stands at elevation 5, but the fixed reach
  ;; limits do not depend on its height.
  (has-location boundary-agent boundary-origin)
  (has-height boundary-agent 2)
  (has-elevation boundary-origin 5)

  (has-location identity-box boundary-origin)

  (has-location upper-box upper-site)
  (has-elevation upper-site 6)
  (reach-via boundary-origin () upper-site)

  (has-location highest-box highest-site)
  (has-elevation highest-site 13/2)
  (reach-via boundary-origin () highest-site)

  (has-location lower-jammer lower-site)
  (has-elevation lower-site 4)
  (reach-via boundary-origin () lower-site)

  (has-location same-level-connector same-level-site)
  (has-elevation same-level-site 5)
  (reach-via boundary-origin () same-level-site)

  ;; Both locations are reachable, so only vertical distance rejects these objects.
  (has-location too-high-box too-high-site)
  (has-elevation too-high-site 7)
  (reach-via boundary-origin () too-high-site)

  (has-location too-low-jammer too-low-site)
  (has-elevation too-low-site 3)
  (reach-via boundary-origin () too-low-site)

  ;; Same elevation as the boundary agent but deliberately disconnected.
  (has-location disconnected-connector disconnected-site)
  (has-elevation disconnected-site 5)

  ;; Full-hand negative: every other condition succeeds by identity.
  (has-location holding-agent holding-site)
  (holding holding-agent held-box)
  (has-location available-connector holding-site)

  ;; Held-tray exception: the bearer stands on the ground, so the tray's top is 3/2 up.
  (has-location tray-bearer tray-site)
  (holding tray-bearer held-tray)
  (has-location held-tray tray-site)
  (has-location tray-jammer tray-site)
  (on tray-jammer held-tray)
  (has-location ground-agent tray-site)
  (has-location step-box tray-site)
  (has-location raised-agent tray-site)
  (on raised-agent step-box)

  ;; Occupied-box policy boundary.  The shared role ignores occupancy; PICKUP-BOX
  ;; adds that public action-specific precondition.
  (has-location occupancy-agent occupied-site)
  (has-location box-rider occupied-site)
  (has-location occupied-box occupied-site)
  (on box-rider occupied-box))


;;;; CHARACTERIZATION QUERY AND GOAL ;;;;


(define-query pickup-scenarios-valid ()
  (and
    ;; Positive cargo matrix: identity, upper boundary, lower boundary, and an
    ;; authored same-level reach edge.
    (not (exists (?cargo cargo)
           (holding boundary-agent ?cargo)))
    (= (base boundary-agent) 5)
    (= (object-height boundary-agent) 2)

    (= (base identity-box) 5)
    (reachable nil boundary-origin boundary-origin)
    (pickup-clear
      boundary-agent boundary-origin identity-box boundary-origin)

    (= (base upper-box) 6)
    (reachable nil upper-site boundary-origin)
    (within-agent-vertical-reach boundary-agent 6)
    (pickup-clear boundary-agent boundary-origin upper-box upper-site)

    ;; Picking up reaches higher than setting down.
    (= (base highest-box) 13/2)
    (reachable nil highest-site boundary-origin)
    (pickup-clear boundary-agent boundary-origin highest-box highest-site)
    (not (within-agent-placement-reach boundary-agent 13/2))

    (= (base lower-jammer) 4)
    (reachable nil lower-site boundary-origin)
    (within-agent-vertical-reach boundary-agent 4)
    (pickup-clear boundary-agent boundary-origin lower-jammer lower-site)

    (= (base same-level-connector) 5)
    (reachable nil same-level-site boundary-origin)
    (pickup-clear
      boundary-agent boundary-origin same-level-connector same-level-site)

    ;; Beyond either inclusive boundary only vertical reach fails.
    (= (base too-high-box) 7)
    (reachable nil too-high-site boundary-origin)
    (not (within-agent-vertical-reach boundary-agent 7))
    (not (pickup-clear
           boundary-agent boundary-origin too-high-box too-high-site))

    (= (base too-low-jammer) 3)
    (reachable nil too-low-site boundary-origin)
    (not (within-agent-vertical-reach boundary-agent 3))
    (not (pickup-clear
           boundary-agent boundary-origin too-low-jammer too-low-site))

    ;; Reachability is independently necessary even at the agent's own elevation.
    (= (base disconnected-connector) 5)
    (within-agent-vertical-reach boundary-agent 5)
    (not (reachable nil disconnected-site boundary-origin))
    (not (pickup-clear
           boundary-agent boundary-origin
           disconnected-connector disconnected-site))

    ;; Holding any cargo independently rejects an otherwise valid identity pickup.
    (holding holding-agent held-box)
    (has-location available-connector holding-site)
    (= (base holding-agent)
       (base available-connector))
    (reachable nil holding-site holding-site)
    (within-agent-vertical-reach
      holding-agent (base available-connector))
    (not (pickup-clear
           holding-agent holding-site available-connector holding-site))

    ;; An object on a held tray is within the pickup limit of an agent on the ground, but
    ;; only a raised agent may take it.
    (= (base tray-jammer) 3/2)
    (= (base ground-agent) 0)
    (<= (base tray-jammer) *pickup-reach-limit*)
    (not (pickup-clear ground-agent tray-site tray-jammer tray-site))
    (= (base raised-agent) 1)
    (pickup-clear raised-agent tray-site tray-jammer tray-site)

    ;; Support occupancy is deliberately outside the shared role.
    (not (exists (?cargo cargo)
           (holding occupancy-agent ?cargo)))
    (on box-rider occupied-box)
    (support-occupied occupied-box)
    (reachable nil occupied-site occupied-site)
    (within-agent-vertical-reach
      occupancy-agent (base occupied-box))
    (pickup-clear
      occupancy-agent occupied-site occupied-box occupied-site)))


(define-goal
  (pickup-scenarios-valid))
