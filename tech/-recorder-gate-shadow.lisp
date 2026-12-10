;;; Filename: -recorder-gate-shadow.lisp

;;; Recording-side gate state.  Ghost-only controller and jammer readings derive a distinct
;;; OPEN value, exposed through -recording-shadow-policy's gate-view hook.
;;;
;;; REQUIRES:
;;;   nested : -recorder-controls-shadow; -recorder-jamming-shadow (optional jammer);
;;;            -gate (recording-shadow-gate-open neutral hook); -propagation
;;;   conditional : jamming and jammer-sees-target (jammer), guarded by an exists over
;;;            jammer
;;; PROVIDES:
;;;   relation : recording-open
;;;   query    : recording-shadow-gate-open override
;;;   update   : update-recording-gate-status!
;;;   lifecycle: reset and seed clauses for recording-open

(include-tech -recorder-controls-shadow)
(include-tech -recorder-jamming-shadow)
(include-tech -gate)
(include-tech -propagation)

(in-package :ww)


(define-dynamic-relations
  (recording-open gate))


(define-derived-relations
  recording-open)


(define-query recording-shadow-gate-open (?gate)
  (and (gate ?gate)
       (recording-open ?gate)))


(define-update update-recording-gate-status! ()
  ;; A mapped ghost jammer supplies the same force-open override as ordinary playback, while
  ;; it sees the gate in the recording view (the ghost jammer itself selects that view); a
  ;; mapped live jammer is absent from this view.
  (doall (?gate gate)
    (if (or (exists (?j jammer)
              (and (ghost-recording-object ?j)
                   (jamming ?j ?gate)
                   (jammer-sees-target ?j ?j ?gate)))
            (recording-control-on ?gate nil))
      (recording-open ?gate)
      (not (recording-open ?gate)))))


(register-recorder-shadow-lifecycle
  'gate
  ;; Reset: clear gate facts inherited from the preceding recording cycle.
  '(doall (?gate gate)
     (not (recording-open ?gate)))
  ;; Seed: the recorder copies each gate as it stands.  Worked out from scratch, a gate held
  ;; open only by a beam through it would start closed and stay so.
  '(doall (?gate gate)
     (if (open ?gate)
       (recording-open ?gate))))
