(in-package #:supervisor-protocol)

;;; One lock per supervisor (slot LOCK) guards the registry, the counters, every
;;; unit's state slots and the event log; one condition variable (slot CV) is
;;; broadcast on every change. No user code (executor GFs, sinks, callbacks,
;;; thread bodies, condition handlers) runs while the lock is held.
;;;
;;; Each launch is watched by one waiter thread: EXECUTOR-WAIT (no timeout),
;;; EXECUTOR-RELEASE, then the final state is published under the lock. A unit's
;;; GEN counts its launches; a waiter publishes only while its generation is
;;; current and the unit was not abandoned. A restart is the same waiter thread
;;; sleeping the backoff on the cv (a stop clears RESTART-PENDING and wakes it),
;;; then relaunching and waiting for the new launch.

(defvar *supervisors* '() "Live supervisors, oldest first.")
(defvar *supervisors-lock* (bt2:make-lock :name "supervisor registry"))

;;; ------------------------------------------------------------------
;;; Internal helpers

(defun %graceful-p (unit)
  (and (executor-supports-p (unit-executor unit) :graceful-stop) t))

(defun %stale-p (unit gen)
  (or (slot-value unit 'abandoned-p) (/= gen (slot-value unit 'gen))))

(defun %lru (units)
  (let ((best nil))
    (dolist (u units best)
      (when (or (null best) (< (unit-last-used u) (unit-last-used best)))
        (setf best u)))))

(defun %touch (sup unit)
  "Lock held."
  (setf (slot-value unit 'last-used) (incf (slot-value sup 'tick))))

(defun %scope-subtree (scope)
  "SCOPE and its descendants (lock held)."
  (cons scope (loop for c in (scope-children scope) append (%scope-subtree c))))

(defun %owned-by-p (unit scope recursive)
  (if recursive
      (loop for s = (unit-owner unit) then (scope-parent s)
            while s thereis (eq s scope))
      (eq (unit-owner unit) scope)))

(defun %matches-p (value spec)
  (if (listp spec) (member value spec) (eq value spec)))

(defun %labels-match-p (unit labels)
  (let ((have (unit-labels unit)))
    (loop for (k v) on labels by #'cddr
          always (loop for (hk hv) on have by #'cddr
                       thereis (and (eq hk k) (equal hv v))))))

(defun %discard-unstarted-sink (unit)
  "START-UNIT's launch failed (lock NOT held): close UNIT's sink; a log sink's directory
goes too (its id is rolled back and the unit never ran). Never signals."
  (let ((sink (unit-output-sink unit)))
    (when sink
      (setf (slot-value unit 'output-sink) nil)
      (%dropping-errors ("closing the output sink failed" unit) (sink-close sink))
      (when (typep sink 'log-sink)
        (let ((dir (log-sink-directory sink)))
          (%forget-log dir)
          (%dropping-errors ("deleting the log of a unit that never ran failed" unit)
            (pathlib:rmtree dir :missing-ok t)))))))

(defun %sink-close-quietly (unit)
  (let ((sink (unit-output-sink unit)))
    (when sink
      ;; A broken sink must not take the supervisor's own threads down.
      (%dropping-errors ("closing the output sink failed" unit) (sink-close sink)))))

(defun %after-finish (unit)
  "UNIT became finished (lock NOT held): drop its file (unless abandoned), close its sink."
  (unless (slot-value unit 'abandoned-p) (%delete-unit-file unit))
  (%sink-close-quietly unit))

(defun %send-stop (unit force)
  "EXECUTOR-STOP on UNIT's current handle (lock NOT held)."
  (let ((handle (slot-value unit 'handle)))
    (when handle
      ;; A misbehaving custom executor: the escalation (force, stop-failed) still applies.
      (%dropping-errors ("executor-stop failed" unit)
        (executor-stop (unit-executor unit) unit handle :force force)))))

(defun %end-refused-launch (unit handle)
  "UNIT's new launch HANDLE is not wanted: its scope or supervisor closed, or the unit
was abandoned, while it launched (lock NOT held). No waiter runs for it, so it is
stopped by force and released here (a confined launch's private directory too). The
caller deals with the sink."
  (let ((exec (unit-executor unit)))
    (%executor-started exec unit handle)
    (%dropping-errors ("executor-stop failed" unit) (executor-stop exec unit handle :force t))
    (%dropping-errors ("executor-wait failed" unit) (executor-wait exec unit handle :timeout 5))
    (%dropping-errors ("executor-release failed" unit) (executor-release exec unit handle))))

(defun %launch (unit)
  "Launch UNIT (lock NOT held). → (values handle pid pgid os-start). Errors propagate."
  (let* ((exec (unit-executor unit))
         (handle (executor-launch exec unit))
         (pid (executor-pid exec handle))
         (pgid (executor-pgid exec handle)))
    (values handle pid pgid (and pid (os-process-start-time pid)))))

(defun %set-launched (sup unit handle pid pgid os-start)
  "Lock held: record a successful launch and publish :STARTING → :RUNNING."
  (setf (slot-value unit 'handle) handle
        (slot-value unit 'pid) pid
        (slot-value unit 'pgid) pgid
        (slot-value unit 'os-start-time) os-start
        (slot-value unit 'start-time) (get-universal-time)
        (slot-value unit 'state) :running)
  (%publish sup unit :state :starting :running))

(defun %restart-allowed-p (sup unit state)
  (and (eq state :failed)
       (eq (unit-restart-policy unit) :on-failure)
       (< (unit-restart-count unit) (unit-max-restarts unit))
       (not (supervisor-closed-p sup))
       (not (unit-stop-requested-p unit))))

(defun %schedule-restart (sup unit)
  "Lock held: mark a restart pending, publish :RESTART-SCHEDULED. → the delay."
  (let* ((attempt (1+ (unit-restart-count unit)))
         (delay (restart-delay (unit-backoff unit) attempt)))
    (setf (slot-value unit 'restart-pending) t)
    (%publish sup unit :restart-scheduled :failed :starting
              (list :attempt attempt :delay delay))
    delay))

(defun %final-state (unit code condition)
  (cond ((unit-stop-requested-p unit) :killed)
        ((or condition (and (integerp code) (/= code 0))) :failed)
        (t :exited)))

(defun %spawn-waiter (unit gen handle)
  "Start the waiter of launch GEN; it is recorded as the unit's WAITER (RESTART-UNIT
joins it before it reuses the unit)."
  (setf (slot-value unit 'waiter)
        (bt2:make-thread (lambda () (%waiter unit gen handle))
                         :name (format nil "supervisor waiter ~A" (unit-id unit)))))

(defun %waiter (unit gen handle)
  "One per launch: wait for HANDLE to end, publish the final state; relaunch on a
scheduled restart and go on waiting for the new launch."
  (let ((sup (unit-supervisor unit))
        (exec (unit-executor unit)))
    ;; This thread must never reach the debugger: a custom executor's error is the
    ;; launch's ending condition.
    (loop
      (multiple-value-bind (ended code condition result)
          (handler-case (executor-wait exec unit handle)
            (error (e) (values t nil e nil)))
        (declare (ignore ended))
        (%dropping-errors ("executor-release failed" unit) (executor-release exec unit handle))
        (unless (%stale-p unit gen) (%delete-unit-file unit))
        (let ((delay nil) (finished nil))
          (%with-lock (sup)
            (unless (%stale-p unit gen)
              (let ((from (unit-state unit))
                    (to (%final-state unit code condition)))
                (setf (slot-value unit 'state) to
                      (slot-value unit 'exit-code) code
                      (slot-value unit 'end-condition) condition
                      (slot-value unit 'result) result)
                (%publish sup unit :state from to
                          (list :exit-code code :signal (unit-signal unit)))
                (if (%restart-allowed-p sup unit to)
                    (setf delay (%schedule-restart sup unit))
                    (setf finished t))
                (%broadcast sup))))
          (cond (finished (%after-finish unit) (return))
                ((null delay) (return))
                (t (multiple-value-bind (new-gen new-handle) (%relaunch unit delay)
                     (unless new-handle (return))
                     (setf gen new-gen handle new-handle)))))))))

(defun %relaunch (unit delay)
  "Wait DELAY seconds (a stop cancels), relaunch UNIT. Each failed relaunch is an
attempt. → (values gen handle) of the new launch, or NIL when none happened."
  (let ((sup (unit-supervisor unit))
        (exec (unit-executor unit)))
    (loop
      (let ((deadline (+ (%now) delay)) (go nil) (gen nil) (closed nil))
        (%with-lock (sup)
          (loop
            (cond ((not (slot-value unit 'restart-pending)) (return))
                  ((supervisor-closed-p sup)
                   (setf (slot-value unit 'restart-pending) nil closed t)
                   (%broadcast sup)
                   (return))
                  ((>= (%now) deadline)
                   (setf (slot-value unit 'restart-pending) nil
                         (slot-value unit 'state) :starting
                         gen (incf (slot-value unit 'gen))
                         go t)
                   (incf (slot-value unit 'restart-count))
                   (%publish sup unit :state :failed :starting)
                   (return))
                  (t (%cv-wait sup (- deadline (%now)))))))
        (unless go
          (when closed (%after-finish unit))
          (return nil))
        (multiple-value-bind (handle pid pgid os-start error)
            (handler-case (%launch unit)
              (error (e) (values nil nil nil nil e)))
          (if error
              (let ((next nil) (finished nil))
                (%with-lock (sup)
                  (unless (%stale-p unit gen)
                    (setf (slot-value unit 'state) :failed
                          (slot-value unit 'exit-code) nil
                          (slot-value unit 'end-condition) error)
                    (%publish sup unit :state :starting :failed
                              (list :exit-code nil :signal (unit-signal unit)))
                    (if (%restart-allowed-p sup unit :failed)
                        (setf next (%schedule-restart sup unit))
                        (setf finished t))
                    (%broadcast sup)))
                (cond (finished (%after-finish unit) (return nil))
                      ((null next) (return nil))
                      (t (setf delay next))))
              (let ((stale nil) (stop nil))
                (%with-lock (sup)
                  (if (%stale-p unit gen)
                      (setf stale t)
                      (progn
                        (%set-launched sup unit handle pid pgid os-start)
                        (setf stop (unit-stop-requested-p unit))
                        (%broadcast sup))))
                (when stale
                  ;; Abandoned while relaunching: the new launch must not linger.
                  (%end-refused-launch unit handle)
                  (return nil))
                (%executor-started exec unit handle)
                (unwind-protect (write-unit-file unit)
                  (when stop (%send-stop unit (not (%graceful-p unit)))))
                (return (values gen handle)))))))))

(defun %await (sup units deadline)
  "Wait until none of UNITS is live, or DEADLINE (%NOW seconds). → T when none is."
  (%with-lock (sup)
    (loop
      (when (notany #'unit-live-p units) (return t))
      (let ((left (- deadline (%now))))
        (when (<= left 0) (return nil))
        (%cv-wait sup left)))))

(defun %abandon (sup unit)
  (%with-lock (sup)
    (when (unit-live-p unit)
      (let ((from (unit-state unit)))
        (incf (slot-value unit 'gen))
        (setf (slot-value unit 'abandoned-p) t
              (slot-value unit 'state) :killed)
        (%publish sup unit :state from :killed
                  (list :exit-code nil :signal (unit-signal unit) :abandoned t))
        (%broadcast sup))))
  (%sink-close-quietly unit))

(defun %graceful-phase-escalates-p (sup unit t0 grace)
  "UNIT outlived the graceful phase: signal STOP-TIMEOUT until it ends (→ NIL) or
the stop is to be forced (→ T; also when the condition is unhandled)."
  (loop
    (unless (unit-live-p unit) (return nil))
    (let ((decision
            (restart-case
                (progn (signal 'stop-timeout :supervisor sup :unit unit :phase :graceful
                                             :waited (- (%now) t0))
                       :force)
              (force ()
                :report "Force the stop now."
                :force)
              (keep-waiting ()
                :report "Wait another grace period, then ask again."
                :wait))))
      (ecase decision
        (:force (return t))
        (:wait (%await sup (list unit) (+ (%now) grace)))))))

(defun %stop-wave (sup units grace force-grace)
  "Stop UNITS in one wave: graceful stop to all, one GRACE, STOP-TIMEOUT per unit
still running, force, one FORCE-GRACE, STOP-FAILED per survivor. Pending restarts
are cancelled. → the units it stopped (live or restart pending), in UNITS order."
  (let ((grace (or grace (supervisor-grace sup)))
        (force-grace (or force-grace (supervisor-force-grace sup)))
        (live '()) (cancelled '()) (stopped '()))
    (%with-lock (sup)
      (dolist (u units)
        (cond ((slot-value u 'restart-pending)
               (setf (slot-value u 'restart-pending) nil
                     (slot-value u 'stop-requested-p) t)
               (push u cancelled)
               (push u stopped))
              ((and (unit-live-p u) (not (slot-value u 'abandoned-p)))
               (setf (slot-value u 'stop-requested-p) t)
               (when (unit-pid u)
                 (setf (slot-value u 'stop-signal) (if (%graceful-p u) :term :kill)))
               (push u stopped)
               ;; A thread unit stopping itself only gets the request.
               (unless (eq u *current-unit*) (push u live)))))
      (%broadcast sup))
    (setf live (nreverse live) stopped (nreverse stopped))
    (mapc #'%after-finish cancelled)
    (dolist (u live) (%send-stop u (not (%graceful-p u))))
    (let ((t0 (%now)) (force '()))
      (%await sup live (+ t0 grace))
      (dolist (u live)
        (when (%graceful-phase-escalates-p sup u t0 grace)
          (push u force)))
      (setf force (nreverse force))
      (when force
        (%with-lock (sup)
          (dolist (u force)
            (when (unit-pid u) (setf (slot-value u 'stop-signal) :kill))))
        (dolist (u force) (%send-stop u t))
        (%await sup force (+ (%now) force-grace))
        (dolist (u force)
          (when (unit-live-p u)
            (restart-case (error 'stop-failed :supervisor sup :unit u)
              (abandon ()
                :report "Mark the unit :KILLED and leave it (its unit file stays for the sweep)."
                (%abandon sup u)))))))
    ;; A unit is finished before its waiter closes its sink (outside the lock).
    ;; Close it here too, so its log is complete when the stop returns (#25).
    ;; Idempotent; the waiter's close is a no-op then.
    (dolist (u live)
      (unless (or (unit-live-p u) (slot-value u 'abandoned-p))
        (%sink-close-quietly u)))
    stopped))

(defun %evict-locked (sup unit)
  "Lock held: remove UNIT from the registry, publish :EVICTED."
  (setf (slot-value sup 'units) (delete unit (slot-value sup 'units)))
  (remhash (unit-id unit) (slot-value sup 'by-id))
  (%publish sup unit :evicted (unit-state unit) nil))

(defun %after-evict (unit)
  (%delete-unit-file unit)
  (%sink-close-quietly unit))

(defun %evictable-p (unit)
  (and (unit-finished-p unit) (not (unit-interacting-p unit))
       (not (slot-value unit 'restarting-p))))

(defun %admit (sup kind owner)
  "Lock held. Evict LRU finished units at a cap. → (values verdict limit victim
cap-owner evicted): VERDICT :OK or :FULL."
  (let ((evicted '()))
    (flet ((check (limit member-p)
             (loop
               (let ((set (remove-if-not member-p (slot-value sup 'units))))
                 (when (< (length set) limit) (return nil))
                 (let ((lru (%lru (remove-if-not #'%evictable-p set))))
                   (if lru
                       (progn (%evict-locked sup lru) (push lru evicted))
                       (return (list (%lru (remove-if (lambda (u) (or (unit-finished-p u)
                                                                      (unit-interacting-p u)))
                                                      set))))))))))
      (let ((kind-cap (getf (supervisor-kind-caps sup) kind))
            (owner-cap (supervisor-owner-cap sup)))
        (let ((full (and kind-cap (check kind-cap (lambda (u) (eq (unit-kind u) kind))))))
          (when full
            (return-from %admit (values :full kind-cap (first full) nil evicted))))
        (let ((full (and owner-cap (check owner-cap (lambda (u) (eq (unit-owner u) owner))))))
          (when full
            (return-from %admit (values :full owner-cap (first full) owner evicted))))
        (values :ok nil nil nil evicted)))))

(defun %resolve-owner (sup owner)
  (cond ((null owner)
         (if (and *current-scope* (eq sup (scope-supervisor *current-scope*)))
             *current-scope*
             (supervisor-root-scope sup)))
        ((not (typep owner 'scope))
         (error 'supervisor-error :supervisor sup :message (format nil "not a scope: ~S" owner)))
        ((not (eq sup (scope-supervisor owner)))
         (error 'supervisor-error :supervisor sup
                                  :message "the owner scope belongs to another supervisor"))
        (t owner)))

(defun %exit-hook-function (sup)
  (lambda ()
    (handler-bind ((stop-failed (lambda (c)
                                  (let ((r (find-restart 'abandon c)))
                                    (when r (invoke-restart r))))))
      (shutdown-supervisor sup))))

;;; ------------------------------------------------------------------
;;; Supervisor lifecycle

(defun make-supervisor (&key state-directory (sweep t) (exit-hook t) kind-caps owner-cap
                          (grace +default-grace+) (force-grace +default-force-grace+)
                          (event-capacity +default-event-capacity+)
                          (output-sink-factory 'default-output-sink)
                          (process-executor (make-process-executor))
                          (thread-executor (make-thread-executor))
                          compute-executor
                          (log t)
                          (log-segment-size +default-log-segment-size+)
                          (log-segments +default-log-segments+)
                          (log-total-cap +default-log-total-cap+)
                          (log-max-record +default-log-max-record+)
                          log-error-handler)
  "A new supervisor with its root scope (kind :SUPERVISOR). With STATE-DIRECTORY
(created if missing) process units get unit files, and with SWEEP the orphan
sweep runs first (SUPERVISOR-SWEEP-REPORT). When EXIT-HOOK is true and the runtime
supports exit hooks, register shutdown with PROCESS-PROTOCOL. On normal exit,
an unhandled STOP-TIMEOUT forces and STOP-FAILED abandons.
KIND-CAPS maps kinds to limits in a plist. OWNER-CAP limits each owning scope.
H8b: with STATE-DIRECTORY and LOG, every unit's stdout / stderr goes to rotated
segment files under <state-directory>/units/<supervisor-id>--<unit-id>/ (see
DEFAULT-OUTPUT-SINK): LOG-SEGMENT-SIZE bytes × LOG-SEGMENTS per unit, LOG-MAX-RECORD
output octets per record, LOG-TOTAL-CAP bytes for all of this supervisor's logs.
LOG-ERROR-HANDLER: a function of a LOG-WRITE-ERROR, called when the dynamic
handlers declined; it may invoke RETRY, DROP-TO-MEMORY-ONLY or ABORT-UNIT.
R4d-0: COMPUTE-EXECUTOR (a COMPUTE-EXECUTOR, or NIL) runs START-UNIT :CONFINEMENT units."
  (check-type event-capacity (integer 0))
  (check-type log-segment-size (integer 1))
  (check-type log-segments (integer 1))
  (check-type log-total-cap (integer 0))
  (check-type log-max-record (integer 1))
  (let* ((dir (and state-directory (uiop:ensure-directory-pathname state-directory)))
         (id (format nil "~D-~(~8,'0x~)" (current-pid)
                     (random #x100000000 (make-random-state t))))
         (sup (make-instance 'supervisor :id id :state-directory dir
                                         :kind-caps kind-caps :owner-cap owner-cap
                                         :grace grace :force-grace force-grace
                                         :event-capacity event-capacity
                                         :output-sink-factory output-sink-factory
                                         :process-executor process-executor
                                         :thread-executor thread-executor
                                         :compute-executor compute-executor
                                         :log log :log-segment-size log-segment-size
                                         :log-segments log-segments :log-total-cap log-total-cap
                                         :log-max-record log-max-record
                                         :log-error-handler log-error-handler)))
    (setf (slot-value sup 'root-scope)
          (make-instance 'scope :supervisor sup :kind :supervisor :name (supervisor-id sup)))
    (when dir
      (ensure-directories-exist (unit-file-directory dir))
      (when sweep
        (setf (slot-value sup 'sweep-report) (sweep-orphans dir))))
    (%start-dispatcher sup)
    (bt2:with-lock-held (*supervisors-lock*)
      (when (and exit-hook (pp:exit-hooks-supported-p))
        (setf (slot-value sup 'exit-hook)
              (pp:add-exit-hook (%exit-hook-function sup))))
      (setf *supervisors* (append *supervisors* (list sup))))
    sup))

(defun live-supervisors ()
  "Supervisors in this image not yet shut down, oldest first."
  (bt2:with-lock-held (*supervisors-lock*) (copy-list *supervisors*)))

(defun shutdown-supervisor (supervisor &key grace force-grace)
  "Stop every live unit (one stop wave, see STOP-UNITS), delete the unit files,
close the logs of finished units (their files stay), stop event delivery (subscriptions become inactive), remove the exit hook. Later
START-UNIT / MAKE-SCOPE → SUPERVISOR-CLOSED; queries still answer. Idempotent. → NIL."
  (unless (%with-lock (supervisor)
            (unless (supervisor-closed-p supervisor)
              (setf (slot-value supervisor 'closed-p) t)
              (%broadcast supervisor)
              t))
    (return-from shutdown-supervisor nil))
  (bt2:with-lock-held (*supervisors-lock*)
    (setf *supervisors* (remove supervisor *supervisors*)))
  (unwind-protect
       (%stop-wave supervisor (supervisor-units supervisor) grace force-grace)
    (let ((units (supervisor-units supervisor)))
      (%with-lock (supervisor)
        (dolist (s (%scope-subtree (supervisor-root-scope supervisor)))
          (setf (slot-value s 'closed-p) t)))
      (dolist (u units)
        (unless (slot-value u 'abandoned-p) (%delete-unit-file u)))
      ;; A unit is finished (the stop wave saw it) before its watcher closes
      ;; its sink, outside the lock: close every finished unit's log here, so
      ;; no segment or index is still open when shutdown returns (Windows
      ;; cannot delete an open file). Idempotent; the watcher's close is a no-op.
      (dolist (u units)
        (unless (unit-live-p u) (%sink-close-quietly u))))
    ;; Logs stay; deletes a Windows reader held up are retried once more.
    (ignore-errors (%retry-supervisor-log-deletes supervisor))
    (%stop-dispatcher supervisor)
    (let ((hook (supervisor-exit-hook supervisor)))
      (when hook (pp:remove-exit-hook hook))))
  nil)

(defun supervisor-units (supervisor)
  "Every unit in the registry, in start order (evicted ones are gone)."
  (%with-lock (supervisor) (reverse (slot-value supervisor 'units))))

;;; ------------------------------------------------------------------
;;; Scopes: session › agent › tool source (any depth, any kind keyword)

(defun make-scope (supervisor kind name &key (parent nil parent-p))
  "A child scope of PARENT (default *CURRENT-SCOPE* when it belongs to SUPERVISOR,
else the root). Closed parent → SCOPE-CLOSED; shut-down supervisor →
SUPERVISOR-CLOSED; a PARENT of another supervisor → SUPERVISOR-ERROR."
  (check-type kind keyword)
  (let ((parent (cond ((and parent-p parent)
                       (unless (and (typep parent 'scope) (eq supervisor (scope-supervisor parent)))
                         (error 'supervisor-error :supervisor supervisor
                                                  :message "the parent scope belongs to another supervisor"))
                       parent)
                      ((and (not parent-p) *current-scope*
                            (eq supervisor (scope-supervisor *current-scope*)))
                       *current-scope*)
                      (t (supervisor-root-scope supervisor))))
        (problem nil))
    (let ((scope (%with-lock (supervisor)
                   (cond ((supervisor-closed-p supervisor) (setf problem :supervisor) nil)
                         ((scope-closed-p parent) (setf problem :scope) nil)
                         (t (let ((s (make-instance 'scope :supervisor supervisor :kind kind
                                                           :name name :parent parent)))
                              (setf (slot-value parent 'children)
                                    (append (scope-children parent) (list s)))
                              s))))))
      (case problem
        (:supervisor (error 'supervisor-closed :supervisor supervisor))
        (:scope (error 'scope-closed :supervisor supervisor :scope parent))
        (t scope)))))

(defun scope-units (scope &key (recursive t))
  "Units owned by SCOPE (and, RECURSIVE, by its descendants), in start order."
  (find-units (scope-supervisor scope) :owner scope :recursive recursive))

(defun close-scope (scope &key grace force-grace)
  "Close SCOPE and its descendants and stop every live unit they own, in one stop
wave. Units stay queryable. → the units it stopped. Idempotent (→ NIL). The root
scope → SUPERVISOR-ERROR (use SHUTDOWN-SUPERVISOR)."
  (let ((sup (scope-supervisor scope))
        (targets '()))
    (unless (scope-parent scope)
      (error 'supervisor-error :supervisor sup
                               :message "the root scope closes with shutdown-supervisor"))
    (unless (%with-lock (sup)
              (unless (scope-closed-p scope)
                (let ((scopes (%scope-subtree scope)))
                  (dolist (s scopes) (setf (slot-value s 'closed-p) t))
                  (setf targets (remove-if-not (lambda (u) (and (member (unit-owner u) scopes)
                                                                (not (unit-finished-p u))))
                                               (reverse (slot-value sup 'units)))))
                t))
      (return-from close-scope nil))
    (%stop-wave sup targets grace force-grace)))

(defmacro with-scope ((var supervisor kind name &rest keys) &body body)
  "Run BODY with VAR and *CURRENT-SCOPE* bound to a new scope; close it on any exit
(normal return, non-local exit, an interrupt that unwinds)."
  `(let* ((,var (make-scope ,supervisor ,kind ,name ,@keys))
          (*current-scope* ,var))
     (unwind-protect (progn ,@body)
       (close-scope ,var))))

;;; ------------------------------------------------------------------
;;; Units

(defun start-unit (supervisor kind &key command function owner labels cwd env executor
                                        restart max-restarts backoff interacting
                                        (log t) log-segment-size log-segments confinement
                                        (stdio :log))
  "Register and launch a unit. → the UNIT (state :RUNNING), or NIL when the ABORT
restart was taken.
KIND: a keyword (open set: :SHELL-JOB :LSP :RPC :IMAGE :PTY :SUBAGENT …).
COMMAND (argv list) → the process executor; FUNCTION (of the unit) → the thread
executor; exactly one of them unless EXECUTOR is given.
OWNER: a scope of SUPERVISOR (default: *CURRENT-SCOPE* when it belongs to
SUPERVISOR, else the root). LABELS: plist keyword → value. CWD, ENV: as
PROCESS-PROTOCOL:LAUNCH :DIRECTORY / :ENV.
RESTART :NEVER | :ON-FAILURE (default KIND-DEFAULT-RESTART), MAX-RESTARTS
(default +DEFAULT-MAX-RESTARTS+), BACKOFF (initial factor max), default
+DEFAULT-BACKOFF+. INTERACTING: the initial UNIT-INTERACTING-P.
H8b: LOG NIL keeps this unit's output in memory only; LOG-SEGMENT-SIZE and
LOG-SEGMENTS override the supervisor's (UNIT-LOG-SETTINGS has the effective ones).
R4d-0: CONFINEMENT (a STACK-COMPUTE:CONFINEMENT) runs COMMAND confined, on EXECUTOR
when it is a COMPUTE-EXECUTOR, else on SUPERVISOR-COMPUTE-EXECUTOR. A COMPUTE-EXECUTOR
given without CONFINEMENT uses COMPUTE-EXECUTOR-CONFINEMENT. No compute executor, no
confinement for one, a FUNCTION, or another :EXECUTOR → UNIT-START-ERROR; a
confinement the backend refuses → UNIT-START-ERROR whose cause is the compute
condition (CONFINEMENT-UNSUPPORTED, CONFINEMENT-UNAVAILABLE, INVALID-CONFINEMENT).
STDIO (0.5.0) :LOG (default) or :CHANNEL: stdin and stdout are handed to the caller
(UNIT-CHANNEL-STREAMS), only stderr goes to the unit log; SEND-UNIT-INPUT,
CLOSE-UNIT-INPUT and RESTART-UNIT signal CHANNEL-UNIT-ERROR. A channel unit runs once:
RESTART defaults to :NEVER and :ON-FAILURE is refused (a restarted peer lost its
protocol session; start a new unit). It needs an executor with :CHANNEL (process and
compute executors). Another STDIO, a FUNCTION, or :ON-FAILURE → UNIT-START-ERROR.
STDIO (0.5.0): :LOG (default) or :CHANNEL. A channel unit's stdin and stdout belong to
the caller (UNIT-CHANNEL-STREAMS: character streams, UTF-8); only its stderr goes to
the unit log. SEND-UNIT-INPUT, CLOSE-UNIT-INPUT and RESTART-UNIT on it signal
CHANNEL-UNIT-ERROR. It runs once: RESTART defaults to :NEVER, and :ON-FAILURE is
refused (a restarted peer lost its protocol session; start a new unit instead). It
needs an executor that supports :CHANNEL (the process and compute executors). Another
STDIO value, a FUNCTION, or :ON-FAILURE → UNIT-START-ERROR.
Caps (SUPERVISOR-KIND-CAPS, SUPERVISOR-OWNER-CAP) count retained units, any state.
At a cap the least recently used finished unit is evicted silently; with none,
UNIT-LIMIT-REACHED is signalled (ERROR) with restarts EVICT-LRU (offered when a
live non-interacting victim exists: stop it, evict it, try again) and ABORT
(return NIL). A refused or failed start consumes no id.
Launch failure → UNIT-START-ERROR, nothing registered. Closed owner →
SCOPE-CLOSED. Shut-down supervisor → SUPERVISOR-CLOSED."
  (check-type kind keyword)
  (let ((sup supervisor))
    (when (supervisor-closed-p sup)
      (error 'supervisor-closed :supervisor sup))
    (let* ((exec (cond ((or confinement (typep executor 'compute-executor))
                        (multiple-value-bind (e c)
                            (%confined-executor sup kind command function executor confinement)
                          (setf confinement c)
                          e))
                       (executor executor)
                       ((and command (not function)) (slot-value sup 'process-executor))
                       ((and function (not command)) (slot-value sup 'thread-executor))
                       (t (error 'unit-start-error
                                 :supervisor sup :kind kind :command command
                                 :message (if command
                                              "give :command or :function, not both"
                                              "give :command or :function (or :executor)")))))
           (owner (%resolve-owner sup owner)))
      (%check-stdio sup kind command exec stdio restart)
      ;; Caps: evict silently, or ask (EVICT-LRU / ABORT).
      (loop
        (multiple-value-bind (verdict limit victim cap-owner evicted)
            (%with-lock (sup) (%admit sup kind owner))
          (mapc #'%after-evict evicted)
          (when (eq verdict :ok) (return))
          (restart-case (error 'unit-limit-reached :supervisor sup :kind kind :owner cap-owner
                                                   :limit limit :victim victim)
            (evict-lru ()
              :report "Stop the least recently used live unit, evict it, try again."
              :test (lambda (c) (declare (ignore c)) victim)
              (stop-unit victim)
              (let ((gone (%with-lock (sup)
                            (when (and (gethash (unit-id victim) (slot-value sup 'by-id))
                                       (unit-finished-p victim))
                              (%evict-locked sup victim)
                              t))))
                (when gone (%after-evict victim))))
            (abort ()
              :report "Do not start the unit (START-UNIT returns NIL)."
              (return-from start-unit nil)))))
      ;; Reserve the id; roll it back when the launch fails.
      (let* ((problem nil)
             (n (%with-lock (sup)
                  (cond ((supervisor-closed-p sup) (setf problem :supervisor) nil)
                        ((scope-closed-p owner) (setf problem :scope) nil)
                        (t (incf (gethash kind (slot-value sup 'kind-counters) 0)))))))
        (case problem
          (:supervisor (error 'supervisor-closed :supervisor sup))
          (:scope (error 'scope-closed :supervisor sup :scope owner)))
        (let ((unit (make-instance 'unit :id (format nil "~(~A~)-~D" kind n) :kind kind
                                         :owner owner :labels labels :command command
                                         :function function :cwd cwd :env env
                                         :confinement confinement
                                         :stdio stdio
                                         :restart-policy (or restart
                                                             (if (eq stdio :channel)
                                                                 :never
                                                                 (kind-default-restart kind)))
                                         :max-restarts (or max-restarts +default-max-restarts+)
                                         :backoff (or backoff +default-backoff+)
                                         :interacting interacting
                                         :executor exec :supervisor sup
                                         :log-settings
                                         (list :enabled (and log (supervisor-log-p sup)
                                                             (supervisor-state-directory sup) t)
                                               :segment-size (or log-segment-size
                                                                 (supervisor-log-segment-size sup))
                                               :segments (or log-segments
                                                             (supervisor-log-segments sup))))))
          (flet ((roll-back ()
                   (%with-lock (sup)
                     (when (eql n (gethash kind (slot-value sup 'kind-counters)))
                       (decf (gethash kind (slot-value sup 'kind-counters)))))))
            (multiple-value-bind (handle pid pgid os-start)
                (handler-case
                    (progn
                      (setf (slot-value unit 'output-sink)
                            (funcall (supervisor-output-sink-factory sup) unit))
                      (%launch unit))
                  (unit-start-error (e) (%discard-unstarted-sink unit) (roll-back) (error e))
                  (error (e)
                    (%discard-unstarted-sink unit)
                    (roll-back)
                    (error 'unit-start-error :supervisor sup :kind kind :command command
                                             :cause e)))
              (let ((refused nil) (gen nil))
                (%with-lock (sup)
                  (cond ((supervisor-closed-p sup) (setf refused :supervisor))
                        ((scope-closed-p owner) (setf refused :scope))
                        (t
                         (push unit (slot-value sup 'units))
                         (setf (gethash (unit-id unit) (slot-value sup 'by-id)) unit)
                         (%touch sup unit)
                         (%publish sup unit :state nil :starting)
                         (%set-launched sup unit handle pid pgid os-start)
                         (setf gen (slot-value unit 'gen))
                         (%broadcast sup))))
                (when refused
                  ;; Closed while launching: the launch must not outlive the refusal.
                  (setf (slot-value unit 'stop-requested-p) t
                        (slot-value unit 'handle) handle)
                  (%end-refused-launch unit handle)
                  ;; Before the id is free again: the next unit with it needs a new log.
                  (%discard-unstarted-sink unit)
                  (roll-back)
                  (if (eq refused :supervisor)
                      (error 'supervisor-closed :supervisor sup)
                      (error 'scope-closed :supervisor sup :scope owner)))
                (%executor-started exec unit handle)
                (unwind-protect (write-unit-file unit)
                  (%spawn-waiter unit gen handle))
                unit))))))))

(defun %check-stdio (sup kind command exec stdio restart)
  "START-UNIT's :STDIO checks (see there): a refusal → UNIT-START-ERROR."
  (flet ((refuse (message)
           (error 'unit-start-error :supervisor sup :kind kind :command command
                                    :message message)))
    (unless (member stdio +unit-stdio-modes+)
      (refuse (format nil ":stdio ~S is not one of ~S" stdio +unit-stdio-modes+)))
    (when (eq stdio :channel)
      (unless (executor-supports-p exec :channel)
        (refuse (format nil "~(~A~) cannot run a :stdio :channel unit" (type-of exec))))
      (when (eq restart :on-failure)
        (refuse "a :stdio :channel unit cannot restart (:restart :never; start a new unit)")))))

(defun %refuse-channel (unit operation)
  "CHANNEL-UNIT-ERROR for OPERATION (a string) on the channel UNIT."
  (error 'channel-unit-error :supervisor (unit-supervisor unit) :unit unit
                             :message (format nil "~A: a channel unit's stdin and stdout belong to the caller~:[~;; start a new unit instead~]"
                                              operation (string= operation "restart-unit"))))

(defun stop-unit (unit &key grace force-grace)
  "Stop UNIT and wait for it. → its final state (:KILLED; a unit already finished
keeps its state). Graceful stop (UNIT-STOP-REQUESTED-P becomes T), wait GRACE
(default SUPERVISOR-GRACE) → if still running, SIGNAL STOP-TIMEOUT (phase
:GRACEFUL) with restarts FORCE and KEEP-WAITING (wait another GRACE, then signal
again); unhandled → FORCE. Forced stop, wait FORCE-GRACE → if still running,
ERROR STOP-FAILED with restart ABANDON (mark :KILLED, detail :ABANDONED T, keep
the unit file for the next sweep). A pending restart is cancelled."
  (%stop-wave (unit-supervisor unit) (list unit) grace force-grace)
  (unit-state unit))

(defun stop-units (supervisor &key kind owner (recursive t) labels state grace force-grace)
  "STOP-UNIT on every live unit FIND-UNITS selects, in one wave: graceful stop to
all, one GRACE, STOP-TIMEOUT per unit still running, force, one FORCE-GRACE.
→ the units it stopped."
  (%stop-wave supervisor
              (remove-if (lambda (u) (unit-finished-p u))
                         (find-units supervisor :kind kind :owner owner :recursive recursive
                                                :labels labels :state state))
              grace force-grace))

(defun wait-unit (unit &key timeout)
  "Block until UNIT is finished (final state, no restart pending) or TIMEOUT seconds.
→ (values state exit-code), or NIL on timeout."
  (let* ((sup (unit-supervisor unit))
         (deadline (and timeout (+ (%now) timeout)))
         (done nil) (state nil) (code nil))
    (%with-lock (sup)
      (loop
        (when (unit-finished-p unit)
          (setf done t state (unit-state unit) code (unit-exit-code unit))
          (return))
        (let ((left (and deadline (- deadline (%now)))))
          (when (and left (<= left 0)) (return))
          (%cv-wait sup left))))
    (if done (values state code) nil)))

(defun touch-unit (unit)
  "Mark UNIT used now (LRU). SEND-UNIT-INPUT and UNIT-OUTPUT touch too. → UNIT."
  (let ((sup (unit-supervisor unit)))
    (%with-lock (sup) (%touch sup unit)))
  unit)

(defun send-unit-input (unit text)
  "Write TEXT to UNIT's stdin and flush. Finished → UNIT-NOT-RUNNING; the executor
cannot → EXECUTOR-UNSUPPORTED; stdin closed by CLOSE-UNIT-INPUT on this run →
UNIT-INPUT-CLOSED; a channel unit → CHANNEL-UNIT-ERROR. → T."
  (check-type text string)
  (when (unit-channel-p unit) (%refuse-channel unit "send-unit-input"))
  (let* ((sup (unit-supervisor unit))
         (handle (%with-lock (sup)
                   (%touch sup unit)
                   (and (eq :running (unit-state unit)) (slot-value unit 'handle)))))
    (unless handle
      (error 'unit-not-running :supervisor sup :unit unit))
    (executor-send-input (unit-executor unit) unit handle text)
    t))

(defun unit-output (unit)
  "SINK-TEXT of UNIT's output sink; touches UNIT."
  (touch-unit unit)
  (let ((sink (unit-output-sink unit)))
    (if sink (sink-text sink) "")))

(defmacro with-unit-interaction ((unit) &body body)
  "BODY with UNIT-INTERACTING-P true (never evicted meanwhile); restored after."
  (let ((u (gensym "UNIT")) (old (gensym "OLD")))
    `(let* ((,u ,unit) (,old (unit-interacting-p ,u)))
       (setf (unit-interacting-p ,u) t)
       (unwind-protect (progn ,@body)
         (setf (unit-interacting-p ,u) ,old)))))

;;; ------------------------------------------------------------------
;;; Queries

(defun find-unit (supervisor id)
  "The unit with ID (a string), or NIL."
  (%with-lock (supervisor) (values (gethash id (slot-value supervisor 'by-id)))))

(defun find-units (supervisor &key kind owner (recursive t) labels state)
  "Registry units matching every given filter, in start order. KIND, STATE: a
keyword or a list of them. OWNER: a scope (with its descendants unless RECURSIVE
is NIL). LABELS: a plist; each pair must be in UNIT-LABELS (EQUAL values)."
  (remove-if-not (lambda (u)
                   (and (or (null kind) (%matches-p (unit-kind u) kind))
                        (or (null state) (%matches-p (unit-state u) state))
                        (or (null owner) (%owned-by-p u owner recursive))
                        (or (null labels) (%labels-match-p u labels))))
                 (supervisor-units supervisor)))

;;; ------------------------------------------------------------------
;;; H8b: the supervisor's log accounting
;;;
;;; Every log sink with a unit registers a %LOG-ENTRY (src/log-sink.lisp) with
;;; the unit's supervisor; entries stay when the unit leaves the registry (only
;;; DELETE-UNIT-LOG removes one). Usage is the size of the segment and index
;;; files in the entries' directories. The cap is enforced on the thread that
;;; rotated or closed a log, after its sink lock is released; one enforcer at a
;;; time (a trigger that finds one running leaves a flag it picks up).

(defun %register-log (supervisor sink)
  (let ((entry (make-%log-entry :supervisor supervisor :directory (log-sink-directory sink)
                                :sink sink)))
    (setf (slot-value sink 'entry) entry)
    (bt2:with-lock-held ((slot-value supervisor 'log-lock))
      (setf (slot-value supervisor 'log-entries)
            (append (slot-value supervisor 'log-entries) (list entry))))
    entry))

(defun %log-entries (supervisor)
  (bt2:with-lock-held ((slot-value supervisor 'log-lock))
    (copy-list (slot-value supervisor 'log-entries))))

(defun %log-sink-finished (sink)
  "SINK-CLOSE ran (no lock held): the unit finished, its log may give segments up."
  (let ((entry (slot-value sink 'entry)))
    (when entry
      (let ((sup (%le-supervisor entry)))
        (bt2:with-lock-held ((slot-value sup 'log-lock))
          (unless (%le-finished entry)
            (setf (%le-finished entry) (incf (slot-value sup 'log-tick))
                  (%le-sink entry) nil))))
      (%log-cap-changed sink))))

(defun %log-directory-bytes (directory)
  (loop for p in (and (uiop:directory-exists-p directory)
                      (handler-case (pathlib:fs-iterdir pathlib:*filesystem* directory)
                        (error () nil)))
        when (member (pathname-type p) +segment-file-types+ :test #'equal)
          sum (or (ignore-errors (pathlib:fs-file-size pathlib:*filesystem* p)) 0)))

(defun %log-usage (entries)
  (loop for dir in (remove-duplicates (mapcar #'%le-directory entries) :test #'equal)
        sum (%log-directory-bytes dir)))

(defun supervisor-log-usage (supervisor)
  "Bytes of segment, index and search index (.six, 0.3.0) files of every unit log
this supervisor wrote (units
evicted from the registry included; segments a Windows reader still holds open
count until they are gone). The total cap (SUPERVISOR-LOG-TOTAL-CAP) evicts, after
each rotation and each finished unit, while this is over it: first the segments of
the finished unit that finished earliest (oldest segment first; its newest becomes
a stub), then the oldest segment of a live unit that is not that unit's newest."
  (%log-usage (%log-entries supervisor)))

(defun %delete-path-or-defer (supervisor path)
  (ignore-errors (pathlib:fs-unlink pathlib:*filesystem* path :missing-ok t))
  (when (probe-file path)
    (bt2:with-lock-held ((slot-value supervisor 'log-lock))
      (pushnew path (slot-value supervisor 'log-deferred) :test #'equal))))

(defun %retry-log-deferred (supervisor)
  (let ((paths (bt2:with-lock-held ((slot-value supervisor 'log-lock))
                 (shiftf (slot-value supervisor 'log-deferred) '()))))
    (dolist (p paths) (%delete-path-or-defer supervisor p))))

;;; Stubs. A finished unit gives up its oldest output segment J; its newest
;;; segment is then a stub: three records (header, a :TOTAL-CAP drop marker for
;;; J, end), numbered after the output segments, its lines following the last
;;; line of the log, written atomically, rewritten in place by each later step.
;;; The header's cumulative fields cover everything dropped before J and the
;;; marker covers J, so readers' gap counts stay exact; the end record keeps
;;; LOG-CLOSED-P. The stub is written before J is deleted.

(defun %stub-segment-p (seg)
  "A closed newest segment without output records (a stub, or an empty log's)."
  (and (%segment-closed-p seg)
       (notany (lambda (r) (eq :output (log-record-type r))) (%rs-records seg))))

(defun %segment-output-bytes (seg)
  (loop for r across (%rs-records seg)
        when (eq :output (log-record-type r))
          sum (+ (length (log-record-octets r)) (if (log-record-continued-p r) 0 1))))

(defun %dropped-through (segs)
  (reduce #'max (loop for s in segs
                      append (cons (or (getf (%rs-header s) :dropped-through) 0)
                                   (mapcar (lambda (d) (or (getf d :segment) 0)) (%drops-in s))))
          :initial-value 0))

(defun %stub-octets (line header drop end stride)
  "→ (values segment-octets index-octets) of a stub whose first line is LINE."
  (let ((seg (%make-obuf 512)) (idx (%make-obuf 32))
        (wall (%wall-ms)) (mono (%mono-ms)))
    (%obuf-ascii idx "SPLX")
    (%obuf-u32 idx stride)
    (%obuf-u64 idx line)
    (loop for (type detail) in (list (list :header header) (list :drop drop) (list :end end))
          for l from line
          do (when (zerop (mod (- l line) stride)) (%obuf-u64 idx (%obuf-fill seg)))
             (let ((v (%meta-octets detail)))
               (%write-record seg l wall mono (%type-char type nil) nil v 0 (length v) t)))
    (values (%obuf-octets seg) (%obuf-octets idx))))

(defun %finished-step (supervisor entry)
  "Evict the oldest output segment of ENTRY's (finished) log behind a stub. → T when
the files changed."
  (let* ((dir (%le-directory entry))
         (segs (%scan-log dir))
         (newest (car (last segs)))
         (stub (and newest (%stub-segment-p newest) newest))
         (outputs (if stub (butlast segs) segs)))
    (when (or (null newest) (null outputs) (not (%segment-closed-p newest)))
      (setf (%le-stub-p entry) t)
      (return-from %finished-step nil))
    (let* ((j (first outputs))
           (following (or (second segs) nil))
           (end-record (find :end (%rs-records newest) :key #'log-record-type :from-end t))
           (total (or (getf (log-record-detail end-record) :bytes) 0))
           (number (if stub (%rs-number stub) (1+ (%rs-number newest))))
           (line (if stub
                     (%segment-first-line stub)
                     (1+ (log-record-line (svref (%rs-records newest)
                                                 (1- (length (%rs-records newest))))))))
           (a (or (%segment-first-line j) 1))
           (b (1- (if (and following (not (eq following j)))
                      (or (%segment-first-line following) line)
                      line)))
           (h (or (%rs-header newest) (%rs-header j)))
           (stride (or (%index-header-stride (%read-octets (%rs-idx-path j))) +log-index-stride+)))
      (multiple-value-bind (dr db) (%prefix-drops segs)
        (multiple-value-bind (seg-octets idx-octets)
            (%stub-octets line
                          (append (list :format +log-format+
                                        :supervisor-id (getf h :supervisor-id) :unit-id (getf h :unit-id)
                                        :kind (getf h :kind) :segment number :first-line line
                                        :dropped-through (%dropped-through segs)
                                        :dropped-records dr :dropped-bytes db)
                                  (and (getf h :owner) (list :owner (getf h :owner))))
                          (list :segment (%rs-number j) :first-line a :last-line b
                                :records (1+ (- b a)) :bytes (%segment-output-bytes j)
                                :reason :total-cap)
                          (list :last-line (+ line 2) :bytes total)
                          stride)
          (pathlib:fs-write-atomic pathlib:*filesystem* (%segment-pathname dir number "seg") seg-octets)
          (pathlib:fs-write-atomic pathlib:*filesystem* (%segment-pathname dir number "idx") idx-octets)
          (%delete-path-or-defer supervisor (%rs-path j))
          (%delete-path-or-defer supervisor (%rs-idx-path j))
          (%delete-path-or-defer supervisor (%segment-pathname dir (%rs-number j) "six"))
          t)))))

(defun %log-grew (sink bytes)
  "SINK wrote BYTES more to its files. → true when the supervisor's usage may now be
over its cap (a cap pass is due): the usage of the last pass plus what was
written since, so the cap also holds while a live unit fills its newest segment."
  (let* ((entry (slot-value sink 'entry))
         (sup (and entry (%le-supervisor entry))))
    (when (and sup (plusp bytes))
      (bt2:with-lock-held ((slot-value sup 'log-lock))
        (> (incf (slot-value sup 'log-estimate) bytes)
           (or (slot-value sup 'log-trigger-at) (supervisor-log-total-cap sup)))))))

(defun %note-log-usage (supervisor usage)
  "After a cap pass: USAGE is the new base; over the cap (nothing left to evict), the
next pass waits for some growth."
  (let ((cap (supervisor-log-total-cap supervisor)))
    (bt2:with-lock-held ((slot-value supervisor 'log-lock))
      (setf (slot-value supervisor 'log-estimate) usage
            (slot-value supervisor 'log-trigger-at)
            (if (> usage cap) (+ usage (max 4096 (floor cap 64))) cap)))))

(defun %enforce-log-cap (supervisor failed)
  "One cap pass (LOG-ENFORCING held). FAILED: a function of a condition and a unit id (or
NIL), called for each log that could not give a segment up."
  (%retry-log-deferred supervisor)
  (let ((cap (supervisor-log-total-cap supervisor))
        (busy '()))
    (loop repeat 100000
          do (let* ((entries (%log-entries supervisor))
                    (usage (%log-usage entries)))
               (%note-log-usage supervisor usage)
               (when (<= usage cap) (return))
               (let ((entry
                       (or
                        ;; the finished unit that finished earliest
                        (let ((best nil))
                          (dolist (e entries best)
                            (when (and (%le-finished e) (not (%le-stub-p e)) (not (member e busy))
                                       (or (null best) (< (%le-finished e) (%le-finished best))))
                              (setf best e))))
                        ;; a live unit with a segment older than its newest
                        (find-if (lambda (e)
                                   (let ((sink (%le-sink e)))
                                     (and (not (%le-finished e)) sink (not (member e busy))
                                          (slot-value sink 'retained))))
                                 entries))))
                 (unless entry (return))
                 (unless (handler-case
                             (if (%le-finished entry)
                                 (%finished-step supervisor entry)
                                 (%log-sink-drop-for-cap (%le-sink entry)))
                           (error (e)
                             (funcall failed e (nth-value 1 (%log-ids (%le-directory entry))))
                             nil))
                   (push entry busy)))))))

(defun %log-cap-changed (sink)
  "A rotation or a finished log (no lock held): enforce SINK's supervisor's total cap."
  (let* ((entry (slot-value sink 'entry))
         (sup (and entry (%le-supervisor entry))))
    (when sup
      (let ((*in-critical* t))
        (setf (slot-value sup 'log-enforce-pending) t)
        (loop while (slot-value sup 'log-enforce-pending)
              do (let ((failures '()))
                   (flet ((failed (condition unit-id) (push (cons condition unit-id) failures)))
                     (unless (bt2:acquire-lock (slot-value sup 'log-enforcing) :wait nil)
                       (return))
                     (unwind-protect
                          (progn (setf (slot-value sup 'log-enforce-pending) nil)
                            (handler-case (%enforce-log-cap sup #'failed)
                              (error (e) (failed e nil))))
                       (bt2:release-lock (slot-value sup 'log-enforcing))))
                   ;; After the release: a log backend may write to one of these logs.
                   (loop for (condition . unit-id) in (nreverse failures)
                         do (%log-dropped "enforcing the total log cap failed" condition
                                          :unit-id unit-id :supervisor sup))))))))

(defun %find-live-log-sink (directory)
  "The open LOG-SINK of this image writing into DIRECTORY, or NIL."
  (dolist (sup (live-supervisors))
    (dolist (e (%log-entries sup))
      (let ((sink (%le-sink e)))
        (when (and sink (equal directory (%le-directory e))
                   (not (slot-value sink 'log-closed-p)))
          (return-from %find-live-log-sink sink))))))

(defun %forget-log (directory)
  "DELETE-UNIT-LOG: no supervisor of this image counts DIRECTORY any more."
  (dolist (sup (live-supervisors))
    (bt2:with-lock-held ((slot-value sup 'log-lock))
      (setf (slot-value sup 'log-entries)
            (remove directory (slot-value sup 'log-entries) :key #'%le-directory :test #'equal)))))

(defun %retry-supervisor-log-deletes (supervisor)
  "SHUTDOWN-SUPERVISOR: retry every deferred delete of its logs."
  (%retry-log-deferred supervisor)
  (dolist (e (%log-entries supervisor))
    (let ((sink (%le-sink e)))
      (when sink (ignore-errors (%log-sink-retry-deferred sink))))))

;;; ABORT-UNIT (a LOG-WRITE-ERROR restart): a forced stop request that does not
;;; wait, from the writing thread (a pump keeps reading to EOF; a thread unit's
;;; own thread unwinds once it leaves the sink).

(defun %abort-unit-no-wait (unit)
  (let ((sup (unit-supervisor unit)) (send nil))
    (when sup
      (%with-lock (sup)
        (when (and (unit-live-p unit) (not (slot-value unit 'abandoned-p)))
          (setf (slot-value unit 'restart-pending) nil
                (slot-value unit 'stop-requested-p) t)
          (when (unit-pid unit) (setf (slot-value unit 'stop-signal) :kill))
          (setf send t)
          (%broadcast sup)))
      (when send
        (if (slot-value unit 'handle)
            (%send-stop unit t)
            ;; Output before START-UNIT recorded the handle: stop once it has.
            (bt2:make-thread
             (lambda ()
               (loop repeat 1000
                     until (slot-value unit 'handle)
                     do (sleep 0.01))
               (when (unit-pid unit)
                 (%with-lock (sup) (setf (slot-value unit 'stop-signal) :kill)))
               (%send-stop unit t))
             :name (format nil "supervisor abort ~A" (unit-id unit))))))
    nil))
