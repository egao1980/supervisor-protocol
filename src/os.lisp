(in-package #:supervisor-protocol)

;;; OS processes: the fallback path for crash recovery (the orphan sweep) and
;;; the pid-reuse guard. Portable, no native code: every query and kill runs an
;;; OS command through PROCESS-PROTOCOL:RUN.
;;;
;;;   Unix  (PS-INSPECTOR):  ps -A -o pid= -o ppid= -o pgid= -o rss= -o time= -o lstart=
;;;                          with LC_ALL=C TZ=UTC; kills with kill(1).
;;;   Windows (CIM-INSPECTOR): powershell.exe -NoProfile -NonInteractive -Command
;;;                          Get-CimInstance Win32_Process (ProcessId,
;;;                          ParentProcessId, WorkingSetSize, KernelModeTime +
;;;                          UserModeTime, CreationDate as UTC
;;;                          "yyyyMMddHHmmss.ffffff"); kills with taskkill /F /PID.
;;;
;;; START is an opaque string compared with STRING=; on Windows it also sorts
;;; by time (STRING<). On Unix, whitespace runs in lstart collapse to one space.

(defun current-pid ()
  "The OS pid of this image."
  #+(and sbcl win32)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "GetCurrentProcessId" (function sb-alien:unsigned-long)))
  #+(and sbcl (not win32))
  (sb-unix:unix-getpid)
  #+miser
  (miser-sys:getpid)
  #-(or sbcl miser)
  (error 'supervisor-error :message "current-pid is not implemented on this Lisp"))

(defclass os-process ()
  ((pid :initarg :pid :reader os-process-pid)
   (ppid :initarg :ppid :reader os-process-ppid)
   (pgid :initarg :pgid :initform nil :reader os-process-pgid :documentation "NIL on Windows.")
   (start :initarg :start :reader os-process-start :documentation "Opaque OS start time string.")
   (rss :initarg :rss :initform nil :reader os-process-rss
        :documentation "0.6.0: resident memory in bytes (Windows: the working set), or NIL.")
   (cpu-time :initarg :cpu-time :initform nil :reader os-process-cpu-time
             :documentation "0.6.0: user + system CPU time in seconds (a rational), or NIL.")))

(defmethod print-object ((p os-process) stream)
  (print-unreadable-object (p stream :type t)
    (format stream "~D ppid ~D~@[ pgid ~D~] ~S"
            (os-process-pid p) (os-process-ppid p) (os-process-pgid p) (os-process-start p))))

(defclass os-inspector () ())
(defclass ps-inspector (os-inspector) ()
  (:documentation "Unix (macOS, Linux, BSD): ps(1) and kill(1)."))
(defclass cim-inspector (os-inspector) ()
  (:documentation "Windows: PowerShell Get-CimInstance Win32_Process and taskkill."))

(defun make-ps-inspector () (make-instance 'ps-inspector))
(defun make-cim-inspector () (make-instance 'cim-inspector))

(defun default-os-inspector ()
  "CIM-INSPECTOR on Windows, PS-INSPECTOR elsewhere."
  (if (uiop:os-windows-p) (make-cim-inspector) (make-ps-inspector)))

(defgeneric inspector-list-processes (inspector)
  (:documentation "Every process the OS shows this user, as OS-PROCESSes (one snapshot)."))

;;; Parsing

(defun %whitespace-p (c)
  (member c '(#\Space #\Tab #\Newline #\Return #\Page) :test #'char=))

(defun %split-words (line)
  (loop with words = '() and start = nil
        for i from 0 to (length line)
        for c = (if (< i (length line)) (char line i) #\Space)
        do (cond ((%whitespace-p c)
                  (when start (push (subseq line start i) words) (setf start nil)))
                 ((null start) (setf start i)))
        finally (return (nreverse words))))

(defun %lines (text)
  (with-input-from-string (s text)
    (loop for l = (read-line s nil nil) while l collect l)))

(defun %integer-word (word)
  (and word (every #'digit-char-p word) (plusp (length word))
       (parse-integer word)))

(defun %run-output (argv &rest keys)
  "Run ARGV through PROCESS-PROTOCOL:RUN; → its stdout as a string (exit status ignored)."
  (or (nth-value 1 (apply #'pp:run argv :output :string :error-output nil keys)) ""))

(defun %run-quietly (argv)
  "Run ARGV for its effect; a non-zero exit (e.g. a pid already gone) is not an error."
  (pp:run argv :output nil :error-output nil)
  nil)

(defun %parse-ps-cpu-time (text)
  "ps(1) TIME, [DD-][HH:]MM:SS[.FF] (macOS m:ss.cc, Linux hh:mm:ss) → seconds (a
rational), or NIL."
  (let* ((dash (position #\- text))
         (days (if dash (%integer-word (subseq text 0 dash)) 0))
         (fields (uiop:split-string (if dash (subseq text (1+ dash)) text) :separator ":")))
    (flet ((secs (word)
             (let* ((dot (position #\. word))
                    (whole (%integer-word (subseq word 0 (or dot (length word)))))
                    (frac (and dot (subseq word (1+ dot)))))
               (and whole
                    (if (null frac)
                        whole
                        (let ((f (%integer-word frac)))
                          (and f (+ whole (/ f (expt 10 (length frac)))))))))))
      (when (and days (<= 2 (length fields) 3))
        (let* ((sec (secs (car (last fields))))
               (ints (mapcar #'%integer-word (butlast fields))))
          (when (and sec (every #'identity ints))
            (destructuring-bind (min &optional hours) (reverse ints)
              (+ (* 86400 days) (* 3600 (or hours 0)) (* 60 min) sec))))))))

(defmethod inspector-list-processes ((inspector ps-inspector))
  (loop for line in (%lines (%run-output '("ps" "-A" "-o" "pid=" "-o" "ppid=" "-o" "pgid="
                                           "-o" "rss=" "-o" "time=" "-o" "lstart=")
                                         :env '(("LC_ALL" . "C") ("TZ" . "UTC"))))
        for words = (%split-words line)
        for pid = (%integer-word (first words))
        for ppid = (%integer-word (second words))
        for pgid = (%integer-word (third words))
        for kib = (%integer-word (fourth words))
        when (and pid ppid pgid (nthcdr 5 words))
          collect (make-instance 'os-process :pid pid :ppid ppid :pgid pgid
                                             :rss (and kib (* 1024 kib))
                                             :cpu-time (%parse-ps-cpu-time (fifth words))
                                             :start (format nil "~{~A~^ ~}" (nthcdr 5 words)))))

(defparameter +cim-command+
  "Get-CimInstance Win32_Process | ForEach-Object { '{0} {1} {2} {3} {4}' -f $_.ProcessId, $_.ParentProcessId, $_.WorkingSetSize, ($_.KernelModeTime + $_.UserModeTime), $(if ($_.CreationDate) { $_.CreationDate.ToUniversalTime().ToString('yyyyMMddHHmmss.ffffff') } else { '' }) }"
  "PowerShell: one line per process, pid ppid working-set-bytes cpu-100ns CreationDate (UTC
yyyyMMddHHmmss.ffffff).")

(defmethod inspector-list-processes ((inspector cim-inspector))
  (loop for line in (%lines (%run-output (list "powershell.exe" "-NoProfile" "-NonInteractive"
                                               "-Command" +cim-command+)))
        for words = (%split-words line)
        for pid = (%integer-word (first words))
        for ppid = (%integer-word (second words))
        for ws = (%integer-word (third words))
        for t100 = (%integer-word (fourth words))
        when (and pid ppid)
          collect (make-instance 'os-process :pid pid :ppid ppid :pgid nil
                                             :rss ws
                                             :cpu-time (and t100 (/ t100 10000000))
                                             :start (or (fifth words) ""))))

(defun list-os-processes (&key (inspector (default-os-inspector)))
  (inspector-list-processes inspector))

(defun %find-os-process (pid inspector)
  (find pid (list-os-processes :inspector inspector) :key #'os-process-pid))

(defun os-process-start-time (pid &key (inspector (default-os-inspector)))
  "The START string of PID (as LIST-OS-PROCESSES reports it), or NIL when no such process."
  (let ((p (%find-os-process pid inspector)))
    (and p (os-process-start p))))

(defun %zombie-p (pid inspector)
  "Unix: ps reports PID as a zombie (exited, not reaped)."
  (and (typep inspector 'ps-inspector)
       (let ((stat (string-trim '(#\Space #\Tab #\Newline #\Return)
                                (%run-output (list "ps" "-o" "stat=" "-p" (princ-to-string pid))))))
         (and (plusp (length stat)) (char-equal (char stat 0) #\Z)))))

(defun os-process-alive-p (pid &key start-time (inspector (default-os-inspector)))
  "True when PID exists (and is not a zombie) and, given START-TIME, started then."
  (let ((p (%find-os-process pid inspector)))
    (and p
         (or (null start-time) (string= start-time (os-process-start p)))
         (not (%zombie-p pid inspector)))))

(defun kill-os-processes (pids &key force (inspector (default-os-inspector)))
  "Signal each of PIDS: TERM, or KILL with FORCE (Windows: always taskkill /F, one
/PID each, no /T). Pids already gone are not an error. → NIL."
  (when pids
    (if (typep inspector 'cim-inspector)
        (dolist (pid pids)
          (%run-quietly (list "taskkill" "/F" "/PID" (princ-to-string pid))))
        (%run-quietly (list* "kill" (if force "-KILL" "-TERM")
                             (mapcar #'princ-to-string pids)))))
  nil)

(defun kill-os-process-group (pgid &key force)
  "Unix: kill -TERM (-KILL with FORCE) -- -PGID. Gone is not an error. Windows:
SUPERVISOR-ERROR (no process groups). → NIL."
  (when (uiop:os-windows-p)
    (error 'supervisor-error :message "Windows has no process groups (kill-os-process-group)"))
  (check-type pgid (integer 1))
  (%run-quietly (list "kill" (if force "-KILL" "-TERM") "--" (format nil "-~D" pgid)))
  nil)

;;; Resources (0.6.0, moved from cl-stack-code's unit panel)

(defun %tree-sum (root procs children)
  "→ (values cpu-seconds rss-bytes) of ROOT and its descendants (CHILDREN: ppid → pids)."
  (let ((seen (make-hash-table)) (queue (list root)) (cpu 0) (rss 0))
    (loop while queue
          do (let ((pid (pop queue)))
               (unless (gethash pid seen)
                 (setf (gethash pid seen) t)
                 (let ((p (gethash pid procs)))
                   (when p
                     (incf cpu (or (os-process-cpu-time p) 0))
                     (incf rss (or (os-process-rss p) 0))))
                 (setf queue (append queue (gethash pid children))))))
    (values cpu rss)))

(defun unit-resources (supervisor &optional (units (supervisor-units supervisor))
                       &key (inspector (default-os-inspector)))
  "CPU time and resident memory of the live process units among UNITS (default every
unit of SUPERVISOR), from one LIST-OS-PROCESSES snapshot. → an EQUAL hash table
unit id → (:cpu-time SECONDS :rss BYTES), SECONDS a double-float. A unit's numbers
are sums over its tree: Unix, every process in its process group (UNIT-PGID);
Windows, its pid and the descendants by parent pid. Units without a pid (threads),
finished units and units whose process is gone are left out."
  (let ((table (make-hash-table :test 'equal))
        (live (remove-if-not (lambda (u)
                               (and (eq supervisor (unit-supervisor u))
                                    (unit-pid u) (unit-live-p u)))
                             units)))
    (when live
      (let ((procs (make-hash-table)) (children (make-hash-table)) (groups (make-hash-table)))
        (dolist (p (list-os-processes :inspector inspector))
          (setf (gethash (os-process-pid p) procs) p)
          (unless (= (os-process-pid p) (os-process-ppid p))
            (push (os-process-pid p) (gethash (os-process-ppid p) children)))
          (when (os-process-pgid p)
            (let ((cell (or (gethash (os-process-pgid p) groups)
                            (setf (gethash (os-process-pgid p) groups) (cons 0 0)))))
              (incf (car cell) (or (os-process-cpu-time p) 0))
              (incf (cdr cell) (or (os-process-rss p) 0)))))
        (dolist (u live)
          (let ((cell (and (unit-pgid u) (gethash (unit-pgid u) groups))))
            (cond (cell
                   (setf (gethash (unit-id u) table)
                         (list :cpu-time (float (car cell) 1d0) :rss (cdr cell))))
                  ((gethash (unit-pid u) procs)
                   (multiple-value-bind (cpu rss) (%tree-sum (unit-pid u) procs children)
                     (setf (gethash (unit-id u) table)
                           (list :cpu-time (float cpu 1d0) :rss rss)))))))))
    table))
