(cl:defpackage #:sb-sprof-test
  (:use #:cl #:sb-sprof)
  (:export #:run-tests))

(cl:in-package #:sb-sprof-test)

;#+sb-fasteval (setq sb-ext:*evaluator-mode* :compile)

(defvar *compiler-input* "../contrib/sb-sprof/graph.lisp")
(defvar *compiler-output* "./foo.fasl")
(defvar *sprof-loop-test-max-samples* 50)

(defun spin (seconds)
  (let ((end (+ (get-internal-real-time)
                (* seconds internal-time-units-per-second)))
        (x 0))
    (loop while (< (get-internal-real-time) end)
          do (setq x (sxhash (list x))))
    x))

;;; :TIME mode records timing by default. Samples of each thread must
;;; be in chronological order and fall within the profiling run. The
;;; worker thread exits before the data is converted.
(defun test-timing ()
  (let ((*standard-output* (make-broadcast-stream))
        (start (get-internal-real-time)))
    (sb-sprof:with-profiling (:mode :time :sample-interval 0.005 :reset t)
      #+sb-thread (sb-thread:join-thread (sb-thread:make-thread #'spin :arguments 0.2
                                                                       :name "spinner"))
      (spin 0.2))
    (let ((elapsed-ns (* (- (get-internal-real-time) start)
                         (/ 1000000000 internal-time-units-per-second)))
          (last-times (make-hash-table))
          (n 0))
      (sb-sprof::ensure-sample-data sb-sprof::*samples*)
      (sb-sprof:map-traces
       (lambda (thread trace)
         (let ((wall (sb-sprof:trace-wall-time trace))
               (cpu (sb-sprof:trace-cpu-time trace)))
           (assert (and wall cpu))
           (assert (plusp (sb-sprof:trace-heap-usage trace)))
           ;; GET-INTERNAL-REAL-TIME is coarser than the profiler's clock
           (assert (<= 0 wall (+ elapsed-ns 50000000)))
           (let ((last (gethash thread last-times)))
             (when last
               (assert (<= (car last) wall))
               (assert (<= (cdr last) cpu))))
           (setf (gethash thread last-times) (cons wall cpu))
           (incf n)))
       sb-sprof::*samples*)
      (assert (plusp n))
      (assert (zerop (sb-sprof::samples-untimed-count sb-sprof::*samples*)))
      #+sb-thread
      (assert (find "spinner" (loop for thread being the hash-keys of last-times
                                    collect (sb-thread:thread-name thread))
                    :test #'equal))
      (let ((json (with-output-to-string (s)
                    (sb-sprof:export-to-firefox-profiler-json s))))
        (assert (char= (char json 0) #\{))
        (assert (char= (char json (1- (length json))) #\}))
        ;; With the memory in use.
        (assert (search "\"name\":\"Memory\"" json)))))
  ;; Other modes don't record timing unless asked to. Windows has no :CPU
  ;; mode, but SPIN conses.
  (let ((*standard-output* (make-broadcast-stream)))
    (sb-sprof:with-profiling (:mode #-win32 :cpu #+win32 :alloc :reset t)
      (spin 0.1))
    (sb-sprof::ensure-sample-data sb-sprof::*samples*)
    (sb-sprof:map-traces (lambda (thread trace)
                           (declare (ignore thread))
                           (assert (null (sb-sprof:trace-wall-time trace))))
                         sb-sprof::*samples*)))

;;; Samples that were not collected before profiling again are reported
;;; along with the new ones, on the same timeline.
(defun test-timing-across-runs ()
  (let ((*standard-output* (make-broadcast-stream))
        (last-times (make-hash-table))
        (latest 0))
    (sb-sprof:with-profiling (:mode :time :sample-interval 0.005 :reset t)
      (spin 0.3))
    (sb-sprof:with-profiling (:mode :time :sample-interval 0.005)
      (spin 0.2))
    (sb-sprof::ensure-sample-data sb-sprof::*samples*)
    (sb-sprof:map-traces
     (lambda (thread trace)
       (let ((wall (sb-sprof:trace-wall-time trace)))
         (assert (<= (gethash thread last-times 0) wall))
         (setf (gethash thread last-times) wall
               latest (max latest wall))))
     sb-sprof::*samples*)
    ;; The second run's samples come after the whole of the first run
    (assert (> latest 400000000))))

(defun markers ()
  (let ((markers '()))
    (sb-sprof:map-markers (lambda (&rest marker) (push marker markers)))
    (nreverse markers)))

;;; WITH-MARKER forms and GCs are recorded while profiling, on the same
;;; clock as samples.
(defun test-markers ()
  (let ((*standard-output* (make-broadcast-stream)))
    (sb-sprof:with-marker ("too early") (spin 0.01))
    (sb-sprof:with-profiling (:mode :time :sample-interval 0.005 :reset t)
      (sb-sprof:with-marker ("outer")
        (spin 0.05)
        (assert (equal (multiple-value-list
                        (sb-sprof:with-marker ((list :inner 1))
                          (sb-ext:gc)
                          (values 1 2)))
                       '(1 2)))
        (catch 'out
          (sb-sprof:with-marker ("thrown out of") (throw 'out nil)))
        (spin 0.05)))
    (sb-sprof:with-marker ("too late") (spin 0.01)))
  (let* ((markers (markers))
         (user (remove :user markers :key #'first :test-not #'eq))
         (gcs (remove :gc markers :key #'first :test-not #'eq)))
    (assert (equal (mapcar #'third user)
                   '("outer" (:inner 1) "thrown out of")))
    (assert (apply #'<= (mapcar #'fourth markers)))
    (destructuring-bind (outer inner thrown) user
      (assert (eq (second outer) sb-thread:*current-thread*))
      (assert (<= 0 (fourth outer) (fourth inner) (fifth inner)
                  (fourth thrown) (fifth thrown) (fifth outer)))
      (assert (>= (- (fifth outer) (fourth outer)) 90000000))
      ;; Our own GC
      (let ((gc (find-if (lambda (gc)
                           (<= (fourth inner) (fourth gc) (fifth gc) (fifth inner)))
                         gcs)))
        (assert gc)
        (assert (equal (third gc) "GC"))
        (assert (plusp (getf (sixth gc) :usage-before)))
        (assert (plusp (getf (sixth gc) :usage-after))))
      ;; Samples fall within it
      (let ((n 0))
        (sb-sprof:map-traces
         (lambda (thread trace)
           (when (and (eq thread sb-thread:*current-thread*)
                      (<= (fourth outer) (sb-sprof:trace-wall-time trace)
                          (fifth outer)))
             (incf n)))
         sb-sprof::*samples*)
        (assert (plusp n))))
    (let ((json (with-output-to-string (s)
                  (sb-sprof:export-to-firefox-profiler-json s))))
      (assert (search "thrown out of" json))
      (assert (search "\"UserTiming\"" json))
      (assert (not (search "too late" json)))))
  (sb-sprof:reset)
  (assert (null (markers))))

;;; A marker that isn't over when profiling stops has no end.
(defun test-unfinished-marker ()
  (let ((*standard-output* (make-broadcast-stream)))
    (sb-sprof:reset)
    (sb-sprof:start-profiling :mode :time)
    (sb-sprof:with-marker ("unfinished")
      (spin 0.02)
      (sb-sprof:stop-profiling)))
  (let ((marker (find "unfinished" (markers) :key #'third :test #'equal)))
    (assert marker)
    (assert (null (fifth marker))))
  (sb-sprof:export-to-firefox-profiler-json (make-broadcast-stream))
  (sb-sprof:reset))

(defun run-tests ()
  (proclaim '(sb-ext:muffle-conditions style-warning))
  (sb-sprof:with-profiling (:max-samples *sprof-loop-test-max-samples*
                            :report :flat :loop t :show-progress t)
    ;; Notice that "./foo.fasl" writes into this directory, whereas simply "foo.fasl"
    ;; would write into "../../src/code/"
    ;; Notice also that our file I/O routines are so crappy that 15% of the test
    ;; is spent in lseek, and 12% in write. Just wow!
    ;;            Self        Total        Cumul
    ;;   Nr  Count     %  Count     %  Count     %    Calls  Function
    ;; ------------------------------------------------------------------------
    ;;    1     15  15.0     15  15.0     15  15.0        -  foreign function __lseek
    ;;    2     12  12.0     12  12.0     27  27.0        -  foreign function write
    ;;    3      7   7.0      7   7.0     34  34.0        -  foreign function __pthread_sigmask

    ;;
    (compile-file *compiler-input* :output-file *compiler-output* :print nil))
  (delete-file *compiler-output*)
  (let ((*standard-output* (make-broadcast-stream)))
    ;; This test shows that STOP-SAMPLING and START-SAMPLING on a thread do something.
    ;; Based on rev b6bf65d9 it would seem that the API got broken a little.
    ;; The thread doesn't do a whole lot, which is fine for what it is.
    #+sb-thread
    (let* ((sem (sb-thread:make-semaphore))
           (some-thread (sb-thread:make-thread #'sb-thread:wait-on-semaphore :arguments sem
                                               :name "donothing")))
      (sb-sprof:stop-sampling some-thread)
      (sb-sprof:start-sampling some-thread)
      (sb-thread:signal-semaphore sem)
      ;; Join because when run by run-tests.sh, it's an error to have random leftover threads
      (sb-thread:join-thread some-thread)))
  (test-timing)
  (test-timing-across-runs)
  (test-markers)
  (test-unfinished-marker)
  t)
