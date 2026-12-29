(in-package #:supervisor-protocol/tests)

;;; Supervisor shutdown and the image exit hook.

(deftest shutdown-stops-everything
  (with-temp-dir (dir)
    (with-temp-dir (pids)
      (let* ((sup (make-supervisor :exit-hook nil :state-directory dir))
             (s (make-scope sup :session "s"))
             (job (start-unit sup :shell-job :command (tree-argv pids 2 300) :owner s))
             (th (start-unit sup :subagent :function (cooperative-body)))
             (all (wait-pid-files pids 3)))
        (multiple-value-bind (secs r) (elapsed (lambda () (shutdown-supervisor sup :grace 3)))
          (ok (null r))
          (ok (< secs 4)))
        (ok (supervisor-closed-p sup))
        (ok (eq :killed (unit-state job)))
        (ok (eq :killed (unit-state th)))
        (ok (all-dead-p all))
        (ok (null (units-dir-files dir)) "unit files deleted")
        (ok (scope-closed-p s))
        (ok (equal (list job th) (supervisor-units sup)) "queries still answer")))))

(deftest exit-hook-registration
  (with-supervisor (sup :exit-hook t)
    (let ((hook (supervisor-exit-hook sup)))
      (ok (functionp hook))
      (ok (member hook (pp:exit-hooks)))
      (shutdown-supervisor sup)
      (ng (member hook (pp:exit-hooks)) "removed on shutdown")))
  (with-supervisor (sup :exit-hook nil)
    (ng (supervisor-exit-hook sup))))

(deftest exit-hook-stops-units-when-the-image-exits
  ;; Claude Code: background shells survived the end of the session.
  (with-temp-dir (state)
    (with-temp-dir (pids)
      (let* ((child (launch-child-image
                     (child-units-form state pids :exit-hook t :then "(sb-ext:exit :code 0)")))
             (line (child-ready-line child))
             (pids-seen '()))
        (unwind-protect
             (progn
               (ok line)
               (when line
                 (setf pids-seen (list* (second (ready-pids line)) (read-pid-files pids)))
                 (ok (= 4 (length pids-seen)))
                 (ok (eql 0 (pp:wait (child-handle child) :timeout 60)) "the child exited normally")
                 (ok (all-dead-p pids-seen) "the exit hook stopped every unit and its tree")
                 (ok (null (units-dir-files state)))))
          (kill-pids-quietly pids-seen)
          (ignore-errors (pp:kill (child-handle child) :force t)))))))

(deftest shutdown-closes-the-logs-of-finished-units
  ;; cl-stack-code (Windows): a thread unit finished just before shutdown; its
  ;; watcher had not closed the sink yet (that runs outside the lock, after the
  ;; state change the stop wave waits for), so shutdown returned with
  ;; 00000001.idx open and deleting the state directory failed.
  (with-temp-dir (dir)
    (let* ((sym 'supervisor-protocol::%after-finish)
           (orig (fdefinition sym))
           (gate (list nil))
           (sup (make-supervisor :exit-hook nil :state-directory dir)))
      (setf (fdefinition sym) (lambda (u) (sleep 1) (funcall orig u)))
      (unwind-protect
           (let ((units (loop repeat 3
                              collect (start-unit sup :subagent
                                                  :function (lambda (u)
                                                              (declare (ignore u))
                                                              (write-line "hi")
                                                              (finish-output)
                                                              (loop until (car gate) do (sleep 0.01)))))))
             (setf (car gate) t)
             (shutdown-supervisor sup :grace 3)
             (ok (every (lambda (u)
                          (let ((sink (unit-output-sink u)))
                            (and (typep sink 'log-sink)
                                 (slot-value sink 'supervisor-protocol::log-closed-p)
                                 (null (slot-value sink 'supervisor-protocol::idx-stream))
                                 (null (slot-value sink 'supervisor-protocol::seg-stream)))))
                        units)
                 "every finished unit's segment and index are closed when shutdown returns"))
        (setf (fdefinition sym) orig)
        (setf (car gate) t)
        (%quiet-shutdown sup)
        ;; the delayed watchers finish before the directory goes
        (sleep 1.5)))))

(deftest shutdown-then-delete-the-state-directory
  ;; supervisor-protocol#15 (cl-stack-code, Windows): a stopped :rpc unit's
  ;; 00000001.seg could not be deleted right after SHUTDOWN-SUPERVISOR. Every
  ;; file under the state directory deletes at once, no retry; on Windows a
  ;; failure names the process holding the file.
  (dotimes (round 3)
    (with-temp-dir (dir)
      (let* ((sup (make-supervisor :exit-hook nil :state-directory (merge-pathnames "units/" dir)))
             (gate (list nil))
             (units '()))
        (unwind-protect
             (let* ((scope (make-scope sup :agent "sub"))
                    (sub (start-unit sup :subagent :owner scope
                                     :function (lambda (u) (declare (ignore u))
                                                 (write-line "sub") (finish-output)
                                                 (loop until (car gate) do (sleep 0.02)))))
                    (done (start-unit sup :shell-job :command (exit-argv 0)))
                    (server (start-unit sup :rpc :command (echo-server-argv)))
                    (chatty (start-unit sup :rpc :command (lisp-argv "(loop (write-line \"chatty\") (finish-output) (sleep 0.001))"))))
               (setf units (list sub done server chatty))
               (wait-unit done :timeout 20)
               (wait-until (lambda () (log-closed-p done)) :timeout 10)
               (wait-until (lambda () (let ((n (ignore-errors (log-last-line chatty)))) (and n (plusp n)))) :timeout 20)
               (dolist (u units) (log-tail u 1))
               (setf (car gate) t)
               (%quiet-shutdown sup)
               (ok (every #'log-closed-p units) (format nil "round ~d: every log is closed" round))
               (let ((stuck (undeletable-files dir)))
                 (ok (null stuck)
                     (format nil "round ~d: every file deletes at once~@[; held: ~s~]" round stuck))))
          (setf (car gate) t)
          (%quiet-shutdown sup))))))

(deftest minimal-supervisor-constructs-and-shuts-down
  (let ((sup (make-supervisor :sweep nil :exit-hook nil :log nil)))
    (unwind-protect
         (progn
           (ok (stringp (supervisor-id sup)))
           (ok (typep (supervisor-root-scope sup) 'scope))
           (ok (not (supervisor-closed-p sup)))
           (ok (null (shutdown-supervisor sup)))
           (ok (supervisor-closed-p sup)))
      (unless (supervisor-closed-p sup)
        (%quiet-shutdown sup)))))
