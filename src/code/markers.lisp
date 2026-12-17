;;;; markers: named time intervals, recorded while profiling

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-IMPL")

;;; A statistical profiler can't tell when something began and ended, and
;;; it takes no samples during GC. Markers fill that gap. SUB-GC, TRACE
;;; and SB-SPROF:WITH-MARKER record them, SB-SPROF turns that on and
;;; collects them. They are here, and not in SB-SPROF, since the first two
;;; can't depend on a contrib.

;;; If non-NIL, record markers, up to this many. GCs don't count, since
;;; leaving them out makes samples misleading, and they are few.
(declaim (type (or null (and unsigned-byte fixnum)) *record-markers*))
(define-load-time-global *record-markers* nil)

;;; How many markers were recorded or, past the limit, weren't
(declaim (type fixnum *marker-count*))
(define-load-time-global *marker-count* 0)

;;; The markers recorded, in no particular order
(declaim (type list *markers*))
(define-load-time-global *markers* nil)

(declaim (inline %make-marker))
(defstruct (marker (:constructor %make-marker (thread kind name start end data))
                   (:copier nil))
  ;; The thread that it happened in. For a GC, the one that ran it.
  (thread nil :read-only t)
  (kind nil :type (member :gc :trace :user) :read-only t)
  ;; Any object. It is for whoever reads the marker to print it.
  (name nil :read-only t)
  ;; Times as returned by MARKER-CLOCK. END is NIL until it's over.
  (start 0 :type unsigned-byte :read-only t)
  (end nil :type (or null unsigned-byte))
  ;; a plist
  (data nil :type list))
(!set-load-form-method marker (:target))

;;; The clock that SB-SPROF times samples with, in nanoseconds.
(declaim (inline marker-clock))
(defun marker-clock ()
  (let ((ns (alien-funcall (extern-alien "sb_sprof_clock_ns" (function (unsigned 64))))))
    ;; It takes 146 years for this not to be a fixnum.
    #+64-bit (truly-the (unsigned-byte 62) ns)
    #-64-bit ns))

;;; Record the beginning of something that the current thread does. Return
;;; a marker to call END-MARKER with, or NIL if it wasn't recorded.
(defun begin-marker (kind name)
  (declare (sb-c::tlab :system)) ; outlives any arena
  (let ((limit *record-markers*))
    (when (and limit
               ;; The thread is being profiled. This isn't set without
               ;; threads, when there's no choice.
               #+sb-thread (eql sb-thread::*sprof-enable* 1)
               (< (atomic-incf *marker-count*) limit))
      (let ((marker (%make-marker sb-thread:*current-thread* kind name
                                  (marker-clock) nil nil)))
        (atomic-push marker *markers*)
        marker))))

(defun end-marker (marker &optional data)
  (setf (marker-data marker) data
        (marker-end marker) (marker-clock))
  nil)

;;; Called by SUB-GC in the thread that ran the GC, with interrupts and GC
;;; disabled, once the other threads were allowed to continue.
(defun record-gc-marker (start generation old-usage new-usage)
  (declare (sb-c::tlab :system))
  (let ((thread sb-thread:*current-thread*))
    ;; It isn't one yet if it's a foreign thread that is being initialized.
    (when (typep thread 'sb-thread:thread)
      (atomic-push (%make-marker thread :gc "GC" start (marker-clock)
                                 (list :generation generation
                                       :usage-before old-usage
                                       :usage-after new-usage))
                   *markers*)))
  nil)

(defun start-recording-markers (limit)
  (setf *record-markers* limit))

(defun stop-recording-markers ()
  (setf *record-markers* nil))

;;; Forget the markers recorded so far. Return them, in the order in which
;;; they began, and how many were left out.
(defun take-markers ()
  (let ((markers (loop (let ((old *markers*))
                         (when (eq (cas *markers* old nil) old)
                           (return old)))))
        (count *marker-count*))
    (setf *marker-count* 0)
    (values (stable-sort (reverse markers) #'< :key #'marker-start)
            (- count (count :gc markers :key #'marker-kind :test #'neq)))))
