;;;; Markers: GCs, traced calls and other intervals that aren't sampled.
;;;; They are recorded by src/code/markers.lisp.

(in-package #:sb-sprof)

;;; Markers are small, but a traced function may be called all the time.
(defconstant +max-markers+ 100000)

(define-alien-variable ("sb_sprof_epoch_wall_ns" epoch-wall-ns) (unsigned 64))

(defmacro with-marker ((name) &body body)
  "Evaluate BODY, and record how long that took, as a marker named NAME.

NAME is evaluated, and can be any object. Markers are recorded only in
threads that are being profiled; otherwise, just BODY is evaluated. See
MAP-MARKERS.

    (sb-sprof:with-marker (\"load config\")
      (load-config))

EXPERIMENTAL: Interface subject to change."
  (let ((marker (gensym "MARKER")))
    `(let ((,marker (and sb-impl::*record-markers*
                         (sb-impl::begin-marker :user ,name))))
       (unwind-protect (progn ,@body)
         (when ,marker
           (sb-impl::end-marker ,marker))))))

;;; Move the markers recorded since profiling started into SAMPLES, timed
;;; as its traces are. Each is a list of arguments for MAP-MARKERS.
(defun collect-markers (samples)
  (multiple-value-bind (markers dropped) (sb-impl::take-markers)
    (when (plusp dropped)
      (warn "~D markers were left out, past the first ~D." dropped +max-markers+))
    (let ((epoch epoch-wall-ns)
          (stop (samples-stop-clock samples)))
      (setf (samples-markers samples)
            (append
             (samples-markers samples)
             (loop for marker in markers
                   for start = (sb-impl::marker-start marker)
                   for end = (sb-impl::marker-end marker)
                   for over = (and end (or (not stop) (<= end stop)))
                   collect (list (sb-impl::marker-kind marker)
                                 (sb-impl::marker-thread marker)
                                 (sb-impl::marker-name marker)
                                 (max 0 (- start epoch))
                                 (and over (- end epoch))
                                 (and over (sb-impl::marker-data marker)))))))))

(defun map-markers (function &optional (samples *samples*))
  "Call FUNCTION on each marker recorded in the last profiling run.

Unlike samples, markers say exactly when something began and ended. The
signature of FUNCTION must be compatible with (kind thread name start
end data), where

- KIND is :GC for a garbage collection, :TRACE for a call to a function
  traced with TRACE, or :USER for a WITH-MARKER form;

- THREAD is the SB-THREAD:THREAD instance that it happened in. A garbage
  collection also stops the other threads;

- NAME is what was traced, WITH-MARKER's name, or \"GC\";

- START and END are wallclock times in nanoseconds, comparable to those
  that TRACE-WALL-TIME returns. END is NIL if it was not over when
  profiling stopped;

- DATA is a property list. For :GC, it has the :GENERATION whose
  collection was requested, and the heap's :USAGE-BEFORE and
  :USAGE-AFTER, in bytes. For :TRACE, :NON-LOCAL-EXIT is true if the call
  did not return.

Markers are visited in the order in which they began. Calling this stops
profiling.

EXPERIMENTAL: Interface subject to change."
  (let ((function (sb-kernel:%coerce-callable-to-fun function)))
    (stop-profiling)
    (when samples
      (ensure-sample-data samples)
      (dolist (marker (samples-markers samples))
        (apply function marker)))))
