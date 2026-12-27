(in-package #:supervisor-protocol/tests)

;;; Failures the supervisor drops are warnings through log-protocol (#32).

(defclass capturing-log-backend (stack-log:log-backend)
  ((lock :initform (bt2:make-lock))
   (records :initform '())))

(defmethod stack-log:backend-log ((backend capturing-log-backend) level logger message
                                  &key fields layout format)
  (declare (ignore layout format))
  (with-slots (lock records) backend
    (bt2:with-lock-held (lock)
      (push (list* :level level :logger logger :what message
                   :into-a-unit-log (typep *error-output* 'sink-output-stream)
                   fields)
            records))))

(defun captured (backend)
  "The records BACKEND got, oldest first: (:level :logger :what . fields)."
  (with-slots (lock records) backend
    (bt2:with-lock-held (lock) (reverse records))))

(deffixture captured-log ()
  "A CAPTURING-LOG-BACKEND as the log backend of every thread."
  (let ((old stack-log:*log-backend*)
        (backend (make-instance 'capturing-log-backend)))
    (setf stack-log:*log-backend* backend)
    (yield backend)
    (setf stack-log:*log-backend* old)))

;;; Runs until a stop, which signals (the unit ends all the same), as does the release.
(defclass complaining-executor (executor) ((stopped :initform nil)))

(defmethod executor-launch ((e complaining-executor) unit) (declare (ignore unit)) :handle)
(defmethod executor-pid ((e complaining-executor) handle) (declare (ignore handle)) nil)
(defmethod executor-pgid ((e complaining-executor) handle) (declare (ignore handle)) nil)
(defmethod executor-stop ((e complaining-executor) unit handle &key force)
  (declare (ignore unit handle force))
  (setf (slot-value e 'stopped) t)
  (error "stop complaint"))
(defmethod executor-wait ((e complaining-executor) unit handle &key timeout)
  (declare (ignore unit handle))
  (if (wait-until (lambda () (slot-value e 'stopped)) :timeout (or timeout 30))
      (values t 0 nil nil)
      nil))
(defmethod executor-alive-p ((e complaining-executor) unit handle)
  (declare (ignore unit handle))
  (not (slot-value e 'stopped)))
(defmethod executor-release ((e complaining-executor) unit handle)
  (declare (ignore unit handle))
  (error "release complaint"))
(defmethod executor-supports-p ((e complaining-executor) capability)
  (declare (ignore capability))
  nil)

(deftest dropped-executor-errors-are-logged
  (with-fixture (log captured-log)
    (with-supervisor (sup)
      (let ((u (start-unit sup :subagent :executor (make-instance 'complaining-executor))))
        (ok (eq :killed (stop-unit u :grace 5)) "the unit ends all the same")
        (let ((records (captured log)))
          (ok (equal '(("executor-release failed" "release complaint")
                       ("executor-stop failed" "stop complaint"))
                     ;; The stopping thread and the waiter log at the same time.
                     (sort (mapcar (lambda (r) (list (getf r :what) (getf r :message))) records)
                           #'string< :key #'first))
              "one line each")
          (dolist (r records)
            (ok (eq :warn (getf r :level)))
            (ok (string= "SUPERVISOR-PROTOCOL" (getf r :logger)))
            (ok (equal (unit-id u) (getf r :unit)))
            (ok (equal (supervisor-id sup) (getf r :supervisor)))
            (ok (eq 'simple-error (getf r :condition)))))))))

(defclass unclosable-sink (head-tail-buffer) ())
(defmethod sink-close ((sink unclosable-sink)) (error "close complaint"))

(deftest a-failed-sink-close-is-logged
  (with-fixture (log captured-log)
    (with-supervisor (sup :output-sink-factory (lambda (unit)
                                                 (declare (ignore unit))
                                                 (make-instance 'unclosable-sink)))
      (let ((u (start-unit sup :subagent :function (constantly :done))))
        (ok (eq :exited (wait-unit u :timeout 10)))
        (ok (wait-until (lambda () (captured log))))
        (ok (equal '("closing the output sink failed") (mapcar (lambda (r) (getf r :what)) (captured log))))))))

(deftest a-refusing-sink-is-logged-once
  (with-fixture (log captured-log)
    (with-supervisor (sup :output-sink-factory (lambda (unit)
                                                 (declare (ignore unit))
                                                 (make-instance 'refusing-sink)))
      (let ((u (start-unit sup :shell-job :command (%flood-argv "*standard-output*"))))
        (ok (eq :exited (wait-unit u :timeout 60)))
        (let ((records (captured log)))
          (ok (= 1 (length records)))
          (ok (equal "no room" (getf (first records) :message)))
          (ok (equal (unit-id u) (getf (first records) :unit))))))))

(deftest a-failing-log-backend-changes-nothing
  (with-fixture (log captured-log)
    (declare (ignore log))
    (setf stack-log:*log-backend* :no-backend) ; BACKEND-LOG has no method for it
    (with-supervisor (sup)
      (let ((u (start-unit sup :subagent :executor (make-instance 'complaining-executor))))
        (ok (eq :killed (stop-unit u :grace 5)))))))

(deftest a-failed-cap-pass-is-logged
  (with-fixture (log captured-log)
    (with-temp-dir (dir)
      (with-supervisor (sup :state-directory dir :log-segment-size 2048 :log-segments 8
                            :log-total-cap 6000 :log-max-record 512)
        (let* ((u1 (start-unit sup :subagent :function (writer-body (numbered-lines "a" 50))))
               (log-dir (unit-log-dir sup u1)))
          (wait-unit u1 :timeout 30)
          (ok (wait-until (lambda () (log-closed-p u1))))
          (ok (null (captured log)) "under the cap: nothing to say")
          ;; A directory where the stub of U1's log has to go: its eviction fails.
          (ensure-directories-exist
           (merge-pathnames (format nil "~8,'0D.seg/" (1+ (length (segment-files log-dir)))) log-dir))
          (let ((u2 (start-unit sup :subagent :function (writer-body (numbered-lines "b" 200)))))
            (ok (eq :exited (wait-unit u2 :timeout 30)) "the writer goes on"))
          (ok (wait-until (lambda () (captured log))))
          (let ((records (captured log)))
            (ok (every (lambda (r) (string= "enforcing the total log cap failed" (getf r :what))) records))
            (ok (every (lambda (r) (equal (unit-id u1) (getf r :unit))) records) "names U1")
            (ok (notany (lambda (r) (getf r :into-a-unit-log)) records)
                "written outside the log of the unit that was writing")))))))
