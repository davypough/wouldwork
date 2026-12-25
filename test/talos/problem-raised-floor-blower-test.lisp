;;; Filename: problem-raised-floor-blower-test.lisp

;;; A floor blower raised by HAS-HEIGHT, as one built into a pedestal with no room beside its
;;; stream (told by D, 2026-12-22, cloud-bouncer's pedestal1).  Three such blowers, each with its
;;; top 2 above its site's ground:
;;;
;;;   blower1 runs.  walker, on box1 at near1 and holding box2, jumps across open floor onto
;;;           it, rides up, and puts box2 down, which lands on the ground at site1.
;;;           ground-agent, on the ground at site1, can neither step nor jump onto it;
;;;   blower2 is stopped.  rester stands on it and gets off by jumping; jumper, on the terrace
;;;           above, can jump down past rester to the ground, but not onto the taken top;
;;;   blower3 is stopped.  box3, which starts at its hover, falls onto its top;
;;;   blower4 is stopped and clear, and jumper4 can jump down onto it from the terrace.
;;;
;;; Expected minimum path length: two -- walker's jump and putting box2 down.

(in-package :ww)


(ww-set *problem-name* raised-floor-blower-test)

(ww-set *problem-type* planning)

(ww-set *solution-type* min-length)

(ww-set *tree-or-graph* graph)

(ww-set *depth-cutoff* 2)

(setf *expected-min-length* 2)


;;;; TYPES ;;;;


(define-types
  agent (walker ground-agent rester jumper jumper4)
  box (box1 box2 box3)
  floor-blower (blower1 blower2 blower3 blower4)
  pressure-plate (plate1)
  edge (edge2 edge4)
  location (site1 near1 loft1 site2 loft2 terrace2 site3 loft3 site4 loft4 terrace4 plate-site))


;;;; TECHNOLOGY INCLUDES ;;;;


(include-tech floor-blower)
(include-tech step)
(include-tech jump)
(include-tech box)
(include-tech plate)
(include-tech walkability)


;;;; INITIALIZATION ;;;;


(define-init
  (boundary-wall ((0 0) (40 0) (40 20) (0 20) (0 0)))
  (location-coords> plate-site 2 18)
  (has-position plate1 plate-site)

  (location-coords> site1 4 4)
  (location-coords> near1 6 4)
  (location-coords> loft1 4 4 5)
  (has-position blower1 site1)
  (has-height blower1 2)
  (aimed-at blower1 loft1)
  (has-location box1 near1)
  (has-location walker near1)
  (on walker box1)
  (holding walker box2)
  (has-location ground-agent site1)

  (location-coords> site2 14 4)
  (location-coords> loft2 14 4 5)
  (location-coords> terrace2 14 7 5/2)
  (edge-segment> edge2 13 6 15 6)
  (has-height edge2 5/2)
  (traverse-via> terrace2 ((edge2)) site2)
  (has-position blower2 site2)
  (has-height blower2 2)
  (aimed-at blower2 loft2)
  (controls ((plate1)) blower2 normal)
  (has-location rester site2)
  (on rester blower2)
  (has-location jumper terrace2)

  (location-coords> site3 24 4)
  (location-coords> loft3 24 4 5)
  (has-position blower3 site3)
  (has-height blower3 2)
  (aimed-at blower3 loft3)
  (controls ((plate1)) blower3 normal)
  (has-location box3 loft3)

  (location-coords> site4 34 4)
  (location-coords> loft4 34 4 5)
  (location-coords> terrace4 34 7 5/2)
  (edge-segment> edge4 33 6 35 6)
  (has-height edge4 5/2)
  (traverse-via> terrace4 ((edge4)) site4)
  (has-position blower4 site4)
  (has-height blower4 2)
  (aimed-at blower4 loft4)
  (controls ((plate1)) blower4 normal)
  (has-location jumper4 terrace4))


(define-init-action initialize-derived-state
  0
  ()
  (always-true)
  ()
  (assert (propagate-changes!)))


;;;; CHARACTERIZATION ;;;;


(define-test-helper raised-blower-transitions (agent)
  "AGENT's support transitions at the start, each as (mode destination-configuration)."
  (loop for (mode nil nil destination)
          in (funcall 'configuration-transition-results *start-state* agent)
        collect (list mode destination)))


(define-test-claim top-is-raised-above-the-ground
  (= (location-elevation *start-state* 'site2) 0)
  (= (top *start-state* 'blower2) 2)
  (= (base *start-state* 'rester) 2))


(define-test-claim not-mounted-from-the-ground
  (null (raised-blower-transitions 'ground-agent)))


(define-test-claim left-by-jumping
  (equal (raised-blower-transitions 'rester) '((jump (site2 ground)))))


(define-test-claim reached-by-a-written-jump-when-clear
  (null (raised-blower-transitions 'jumper))
  (equal (raised-blower-transitions 'jumper4) '((jump (site4 blower4)))))


(define-test-claim falling-load-lands-on-the-top
  (= (base *start-state* 'box3) 2)
  (member '(on box3 blower3) (database *start-state*) :test #'equal))


(define-test-claim destination-must-clear-the-top
  (expect-condition
    (lambda ()
      (validate-init-literals
        '((has-position blower1 site1)
          (has-height blower1 2)
          (aimed-at blower1 loft1)
          (location-coords> site1 4 4 0)
          (location-coords> loft1 4 4 3/2))
        :checks '(floor-blowing-init-check)))
    'init-check-failure
    :containing "must be above its source"
    :check 'floor-blowing-init-check))


;;;; GOAL ;;;;


(define-goal
  (and (has-location walker loft1)
       (= (base walker) 5)
       (has-location box2 site1)
       (= (base box2) 0)))


;;;; MUTATIONS ;;;;


(define-query-mutation raised-blower-is-flush raised-floor-blower
  (?object)
  (not t)
  "Treats every floor blower as flush.  ground-agent then steps straight onto a top 2 up, and
   this characterization fails.")


(define-query-mutation raised-blower-offers-no-landing jump-landing-support-at
  (?agent agent ?support jump-landing-support ?location location)
  (and (pedestal ?support)
       (has-position ?support ?location))
  "Offers no jump onto a raised blower.  walker cannot then reach blower1, and this
   characterization fails.")
