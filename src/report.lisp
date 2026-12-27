(in-package #:supervisor-protocol)

;;; Failures the supervisor survives and drops (a release, a stop or a log close that
;;; signalled) are no state changes, so the event stream has nothing about them. Each
;;; one is a warning through log-protocol instead (supervisor-protocol#32).

(defvar *outer-error-output* nil
  "In a thread unit: the *ERROR-OUTPUT* outside its body. The supervisor's own lines go
there, so a warning about a unit's log is never written into that log.")

(defvar *logging-dropped* nil "True while %LOG-DROPPED calls the log backend.")

(defun %log-dropped (what condition &key unit (unit-id (and unit (unit-id unit)))
                                      (supervisor (and unit (unit-supervisor unit))))
  "WHAT (a string) failed with CONDITION and the caller goes on: one warning. Call it
with no supervisor lock held: a log backend is user code. Never signals an ERROR; a
failure that the logging causes itself is not logged again. → NIL."
  (unless *logging-dropped*
    (let ((*logging-dropped* t)
          (*error-output* (or *outer-error-output* *error-output*)))
      (handler-case
          (stack-log:warn what
                          :supervisor (and supervisor (supervisor-id supervisor))
                          :unit unit-id
                          :condition (type-of condition)
                          :message (or (ignore-errors (princ-to-string condition)) "?"))
        (error () nil))))
  nil)

(defmacro %dropping-errors ((what unit) &body body)
  "The value of BODY; an ERROR in it is logged as WHAT of UNIT (%LOG-DROPPED) → NIL."
  `(handler-case (progn ,@body)
     (error (e) (%log-dropped ,what e :unit ,unit))))
