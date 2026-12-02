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
        (assert (char= (char json (1- (length json))) #\})))))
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
  t)
