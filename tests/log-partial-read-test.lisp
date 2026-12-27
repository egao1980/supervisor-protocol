(in-package #:supervisor-protocol/tests)

;;; A read near the end of a log reads little, and says what a read of the whole log
;;; says (#31).

(defclass counting-filesystem (stack-path:local-filesystem)
  ((octets :initform 0 :accessor octets-read)))

(defmethod stack-path:fs-read-range :around ((fs counting-filesystem) pathname start end)
  (declare (ignore pathname start end))
  (let ((v (call-next-method)))
    (incf (octets-read fs) (length v))
    v))

(defun %octets-read (fn)
  "→ the octets that calling FN reads from files."
  (let ((stack-path:*filesystem* (make-instance 'counting-filesystem)))
    (funcall fn)
    (octets-read stack-path:*filesystem*)))

(deftest log-reads-near-the-end-read-little
  (with-temp-dir (dir)
    (with-log-sink (s dir :segment-size 16384 :segments 6 :max-record 128 :index-stride 16)
      (fill-sink s 1500)
      (dolist (state '(:open :closed))
        (when (eq state :closed) (sink-close s))
        (let ((last (log-last-line dir)))
          (ok (= 6 (length (segment-files dir))))
          (loop for (what fn) in (list (list "log-follow from the next line"
                                             (lambda () (log-follow dir :from (1+ last))))
                                       (list "log-tail 1" (lambda () (log-tail dir 1)))
                                       (list "log-read :start last" (lambda () (log-read dir :start last)))
                                       (list "log-last-line" (lambda () (log-last-line dir)))
                                       (list "log-closed-p" (lambda () (log-closed-p dir))))
                do (ok (< (%octets-read fn) 16384)
                       (format nil "~(~A~) log, ~A: less than one segment" state what)))
          (ok (> (%octets-read (lambda () (log-read dir))) (* 4 16384))
              "a full read reads everything"))))))

(defun %gap-list (gaps)
  (mapcar (lambda (g) (list (log-gap-first-line g) (log-gap-last-line g)
                            (log-gap-records g) (log-gap-bytes g) (log-gap-reasons g)))
          gaps))

(defun %same-read-p (records gaps expected-records expected-gaps)
  (and (equal (lines-of records) (lines-of expected-records))
       (equal (texts records) (texts expected-records))
       (equal (%gap-list gaps) expected-gaps)))

(defun %read-differences (dir damage)
  "The reads (LOG-READ and LOG-FOLLOW by start, LOG-TAIL by count) of the log in DIR that
differ from what one read of the whole log says. DAMAGE (a function) runs before each."
  (multiple-value-bind (all all-gaps next) (log-read dir :types '(:header :output :drop :end))
    (let ((gaps (%gap-list all-gaps))
          (output (remove :output all :key #'log-record-type :test-not #'eq))
          (different '()))
      (loop for start from 1 to (+ next 2) by 7
            for records = (remove start output :key #'log-record-line :test #'>)
            for touched = (remove start gaps :key #'second :test #'>)
            do (loop for (fn key) in '((log-read :start) (log-follow :from))
                     do (funcall damage)
                        (multiple-value-bind (r g n) (funcall fn dir key start)
                          (unless (and (%same-read-p r g records touched) (eql n (max start next)))
                            (push (list fn start) different)))))
      (dolist (streams '((:stdout :stderr) (:stderr)))
        (loop with records = (remove-if-not (lambda (r) (member (log-record-stream r) streams)) output)
              with count = (length records)
              for n in (list 0 1 2 30 (1- count) count (1+ count))
              for kept = (last records n)
              for lo = (and kept (log-record-line (first kept)))
              for hi = (and kept (log-record-line (first (last kept))))
              for inside = (remove-if-not (lambda (gap)
                                            (and kept
                                                 (< (first gap) hi)
                                                 (or (> n count) (> (first gap) lo))))
                                          gaps)
              do (funcall damage)
                 (multiple-value-bind (r g) (log-tail dir n :streams streams)
                   (unless (%same-read-p r g kept inside)
                     (push (list 'log-tail n streams) different)))))
      (funcall damage)
      (unless (= (1- next) (log-last-line dir)) (push 'log-last-line different))
      (nreverse different))))

(deftest-parametrize log-partial-reads-agree-with-a-full-read
    ((damage) :ids ("intact" "open" "no-index" "bad-index" "shifted-index" "corrupt-bytes"
                    "corrupt-headers" "missing-segment" "torn-tail")
     (:intact) (:open) (:no-index) (:bad-index) (:shifted-index) (:corrupt-bytes)
     (:corrupt-headers) (:missing-segment) (:torn-tail))
  (with-temp-dir (dir)
    (with-log-sink (s dir :segment-size 4096 :segments 5 :max-record 128 :index-stride 8)
      (loop for line in (numbered-lines "p-" 500)
            for i from 0
            do (write-lines s (if (< (mod i 97) 3) :stderr :stdout) (list line)))
      (unless (eq damage :open) (sink-close s))
      (let ((segs (mapcar (lambda (p) (parse-integer (pathname-name p))) (segment-files dir)))
            (state (sb-ext:seed-random-state 31)))
        (ok (= 5 (length segs)))
        (flet ((scramble (n start end)
                 (let ((v (read-file-octets (seg-path dir n))))
                   (setf (aref v (+ start (random (- (or end (length v)) start) state))) 7)
                   (write-file-octets (seg-path dir n) v)))
               (damage-index (n)
                 (case damage
                   (:no-index (uiop:delete-file-if-exists (idx-path dir n)))
                   (:bad-index (write-file-octets (idx-path dir n) (random-octets 100 :seed n)))
                   (:shifted-index
                    (let ((v (read-file-octets (idx-path dir n))))
                      (loop for i from 24 below (length v) by 8 do (setf (aref v i) 3))
                      (write-file-octets (idx-path dir n) v))))))
          (case damage
            (:corrupt-bytes (dolist (n segs) (dotimes (i 3) (scramble n 300 nil))))
            (:corrupt-headers (dolist (n (last segs 2)) (scramble n 0 20)))
            (:missing-segment (delete-file (seg-path dir (third segs)))
             (delete-file (idx-path dir (third segs))))
            (:torn-tail (append-file-octets (seg-path dir (first (last segs))) (utf8 "9999 torn"))))
          (ok (equal '() (%read-differences dir (lambda () (mapc #'damage-index segs))))))))))
