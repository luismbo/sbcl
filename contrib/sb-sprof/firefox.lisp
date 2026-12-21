(in-package :sb-sprof)

(defstruct fp-node
  id
  name
  debug-info
  children
  ;; name -> child, created when the first child is added
  (child-table nil)
  parent
  func)

(defmethod print-object ((node fp-node) stream)
  (print-unreadable-object (node stream :type t :identity t)
    (format stream "~a id:~a children:~a"
            (fp-node-name node)
            (fp-node-id node)
            (length (fp-node-children node)))))

(defstruct fp-func
  id
  name
  kind
  node)

(defun fp-func-path (func)
  (let ((node (fp-func-node func)))
    (when node
      (let ((info (fp-node-debug-info node)))
        (typecase info
          (sb-di::compiled-debug-fun
           (let ((debug-info (sb-di::compiled-debug-fun-debug-info info)))
             (when debug-info
               (let ((source (sb-c::debug-info-source debug-info)))
                 (when source
                   (let ((namestring (sb-c::debug-source-namestring source)))
                     (when namestring
                       (ignore-errors
                        (native-namestring
                         (translate-logical-pathname namestring)))))))))))))))

(defstruct fp-thread
  thread
  (counter 0)
  (root-node (make-fp-node :name "<root>" :id 0))
  (nodes nil)
  (samples nil)
  (markers nil)
  (func-counter 0)
  (name->func (make-hash-table :test 'equal))
  (funcs nil))

(defmethod print-object ((fp fp-thread) stream)
  (print-unreadable-object (fp stream :type t :identity t)
    (format stream "~a (~a samples)"
            (let ((thread (fp-thread-thread fp)))
              (when thread
                (sb-thread:thread-name thread)))
            (length (fp-thread-samples fp)))))

(defun maybe-skip-prefix (prefix string)
  (if (and (>= (length string)
               (length prefix))
           (string= prefix string :end2 (length prefix)))
      (make-array (- (length string)
                     (length prefix))
                  :element-type (array-element-type string)
                  :displaced-to string
                  :displaced-index-offset (length prefix))
      string))

(defun fp-info-name (info)
  (flet ((clean-name (name)
           ;; Matched by name because not all of these symbols exist
           ;; in every version of SB-C.
           (if (and (consp name)
                    (symbolp (first name))
                    (eq (symbol-package (first name)) (find-package "SB-C"))
                    (member (symbol-name (first name))
                            '("XEP" "TL-XEP" "&MORE-PROCESSOR" "TOP-LEVEL-FORM"
                              "&OPTIONAL-PROCESSOR")
                            :test #'string=))
               (second name)
               name)))
    (typecase info
      (sb-kernel:code-component
       (format nil "~a" info))
      (sb-di::compiled-debug-fun
       (clean-name (sb-di::debug-fun-name info)))
      (sb-di::debug-fun
       (clean-name (sb-di::debug-fun-name info)))
      ;; A PC that could not be attributed to any code, such as a
      ;; foreign function without a dynamic symbol
      (null
       "<unknown>")
      (symbol
       (string info))
      (t
       (coerce info 'string)))))

(defun find-or-make-fp-node (parent debug-info)
  (let ((name (fp-info-name debug-info))
        (table (or (fp-node-child-table parent)
                   (setf (fp-node-child-table parent)
                         (make-hash-table :test 'equalp)))))
    (or (gethash name table)
        (let ((new (make-fp-node :name name
                                 :debug-info debug-info
                                 :parent parent)))
          (push new (fp-node-children parent))
          (setf (gethash name table) new)
          (values new t)))))

(defun fp-intern-node (fp parent debug-info)
  (multiple-value-bind (match new) (find-or-make-fp-node parent debug-info)
    (when new
      (setf (fp-node-id match) (incf (fp-thread-counter fp)))
      (push match (fp-thread-nodes fp))
      (setf (fp-node-func match)
            (or (gethash (fp-node-name match) (fp-thread-name->func fp))
                (let* ((kind (if (typep (fp-node-debug-info match) '(or null string))
                                 :foreign
                                 :lisp))
                       (ffunc (make-fp-func :id (incf (fp-thread-func-counter fp))
                                            :name (ecase kind
                                                    (:lisp
                                                     (string-downcase
                                                      (format nil "~a" (fp-node-name match))))
                                                    (:foreign
                                                     (maybe-skip-prefix "foreign function "
                                                                        (fp-node-name match))))
                                            :kind kind
                                            :node match)))
                  (setf (gethash (fp-node-name match) (fp-thread-name->func fp))
                        ffunc)
                  (push ffunc (fp-thread-funcs fp))
                  ffunc))))
    match))

;;; Return a list of FP-THREADs and the number of samples that were
;;; skipped for lack of timing information.
(defun collect-firefox-profiler-data (samples)
  (let ((threads (make-hash-table))
        (skipped 0))
    (dolist (thread (append (mapcar #'first (samples-sampled-threads samples))
                            ;; These may not have been sampled
                            (loop for (kind thread) in (samples-markers samples)
                                  unless (eq kind :gc) collect thread)))
      (unless (gethash thread threads)
        (let ((fp-thread (make-fp-thread :thread thread)))
          (setf (gethash thread threads) fp-thread)
          (setf (fp-node-func (fp-thread-root-node fp-thread))
                (make-fp-func :id 0 :name "<root>" :kind :foreign)))))
    (map-traces
     (lambda (thread trace)
       (let ((wall-ns (trace-wall-time trace))
             (cpu-ns (trace-cpu-time trace))
             (fp (gethash thread threads)))
         (cond
           ((or (not wall-ns) (not fp))
            (incf skipped))
           (t
            (let ((node (fp-thread-root-node fp))
                  (time-ms (/ wall-ns 1000000d0))
                  (previous (first (fp-thread-samples fp))))
              (map-trace-pc-locs
               (lambda (debug-info pc-offset)
                 (declare (ignore pc-offset))
                 (setq node (fp-intern-node fp node debug-info)))
               trace)
              ;; Firefox Profiler does not tolerate repeated timestamps.
              (when (and previous (<= time-ms (second previous)))
                (setq time-ms (+ (second previous) 1d-6)))
              (push (list node time-ms cpu-ns) (fp-thread-samples fp)))))))
     samples)
    (loop for fp being the hash-values of threads
          do (setf (fp-thread-samples fp) (nreverse (fp-thread-samples fp))))
    (assign-fp-markers (samples-markers samples) threads)
    (values (loop for fp being the hash-values of threads
                  do (setf (fp-thread-samples fp)
                           ;; Convert absolute CPU times into deltas
                           (loop for previous-cpu = nil then cpu
                                 for (node time cpu) in (add-gc-samples fp)
                                 collect (list node time
                                               (and cpu previous-cpu (- cpu previous-cpu)))))
                     (setf (fp-thread-funcs fp)
                           (cons (fp-node-func (fp-thread-root-node fp))
                                 (nreverse (fp-thread-funcs fp))))
                     (setf (fp-thread-nodes fp)
                           (cons (fp-thread-root-node fp)
                                 (nreverse (fp-thread-nodes fp))))
                  collect fp)
            skipped)))

;;; Give each of THREADS, a table of FP-THREADs, those of MARKERS to show
;;; in it. The Firefox Profiler's marker views show the selected thread
;;; only, and a GC stops them all, so it goes in every thread that seems to
;;; have been alive.
(defun assign-fp-markers (markers threads)
  (let ((lifetimes ; from the first to the last sample of each thread
          (loop for fp being the hash-values of threads
                for samples = (fp-thread-samples fp)
                collect (list fp
                              (second (first samples))
                              (second (first (last samples)))))))
    (dolist (marker markers)
      (destructuring-bind (kind thread name start end data) marker
        (declare (ignore name data))
        (if (eq kind :gc)
            (let ((start-ms (/ start 1000000d0))
                  (end-ms (/ (or end start) 1000000d0))
                  (found nil))
              (loop for (fp first-ms last-ms) in lifetimes
                    when (or (eq (fp-thread-thread fp) thread)
                             (and first-ms
                                  (<= first-ms end-ms)
                                  (<= start-ms last-ms)))
                      do (push marker (fp-thread-markers fp))
                         (setq found t))
              (unless found
                (loop for fp being the hash-values of threads
                      do (push marker (fp-thread-markers fp)))))
            (push marker (fp-thread-markers (gethash thread threads)))))))
  (loop for fp being the hash-values of threads
        do (setf (fp-thread-markers fp) (nreverse (fp-thread-markers fp)))))

;;; Return FP's samples along with one without a stack where each GC began.
;;; There are no samples during GC, and the Firefox Profiler takes a sample
;;; to last until the next one, so whatever was running before the GC would
;;; seem to last as long as it did.
(defun add-gc-samples (fp)
  (let ((starts (loop for (kind nil nil start) in (fp-thread-markers fp)
                      when (eq kind :gc) collect (/ start 1000000d0)))
        (result '()))
    (dolist (sample (fp-thread-samples fp) (nreverse result))
      (loop while (and starts (< (first starts) (second sample)))
            do (let ((start (pop starts))
                     (previous (first result)))
                 (when (and previous (< (second previous) start))
                   (destructuring-bind (previous-time previous-cpu) (rest previous)
                     (push (list nil start
                                 ;; Leave CPU time used since then to the
                                 ;; next sample, if this thread ran the GC.
                                 (and previous-cpu (third sample)
                                      (min (third sample)
                                           (+ previous-cpu
                                              (round (* 1000000 (- start previous-time)))))))
                           result)))))
      (push sample result))))

(defun fp-marker-name (kind name)
  (case kind
    (:trace (string-downcase (format nil "~a" name)))
    (t (princ-to-string name))))

(defvar *json-comma-needed* nil)
(defvar *json-stream*)

(defun json-maybe-write-comma ()
  (prog1 *json-comma-needed*
    (if *json-comma-needed*
        (write-char #\, *json-stream*)
        (setq *json-comma-needed* t))))

(defun json-string (string)
  (json-maybe-write-comma)
  (write-char #\" *json-stream*)
  (loop for ch across string
        for replacement = (cdr (assoc ch '((#\\ . "\\\\")
                                           (#\" . "\\\"")
                                           (#\Backspace . "\\b")
                                           (#\Page . "\\f")
                                           (#\Newline . "\\n")
                                           (#\Return . "\\r")
                                           (#\Tab . "\\t"))))
        do (cond (replacement
                  (write-string replacement *json-stream*))
                 ((<= #x0000 (char-code ch) #x001F)
                  (format *json-stream* "\\u~4,'0X" (char-code ch)))
                 ((>= (char-code ch) #x010000)
                  (let* ((offset (- (char-code ch) #x10000))
                         (upper (+ (ldb (byte 10 10) offset) #xD800))
                         (lower (+ (ldb (byte 10 0) offset) #xDC00)))
                    (format *json-stream* "\\u~4,'0X\\u~4,'0X" upper lower)))
                 (t
                  (write-char ch *json-stream*))))
  (write-char #\" *json-stream*))

(defun json-boolean (bool)
  (json-maybe-write-comma)
  (write-string (if bool "true" "false") *json-stream*))

(defun json-null ()
  (json-maybe-write-comma)
  (write-string "null" *json-stream*))

(defun json-number (x)
  (json-maybe-write-comma)
  (etypecase x
    (integer
     (let ((*print-base* 10) (*print-radix* nil))
       (princ x *json-stream*)))
    (real
     ;; Printing a double with the default float format set to double
     ;; omits the exponent marker unless an exponent is needed, in
     ;; which case it is "e", as JSON requires.
     (let ((*read-default-float-format* 'double-float))
       (prin1 (float x 1d0) *json-stream*)))))

(defun json-wrap-call (before after fn)
  (json-maybe-write-comma)
  (when before
    (write-char before *json-stream*))
  (let ((*json-comma-needed* nil))
    (funcall fn))
  (when after
    (write-char after *json-stream*)))

(defmacro json-object (&body body)
  `(json-wrap-call #\{ #\} (lambda () ,@body)))

(defmacro json-array (&body body)
  `(json-wrap-call #\[ #\] (lambda () ,@body)))

(defmacro json-property (name &body body)
  `(json-wrap-call nil nil
                   (lambda ()
                     (json-string ,name)
                     (write-char #\: *json-stream*)
                     (let ((*json-comma-needed* nil))
                       ,@body))))

(defmacro with-json-output (stream &body body)
  `(let ((*json-comma-needed* nil)
         (*json-stream* ,stream))
     ,@body))

;;; The Firefox Profiler draws UserTiming markers in the first category's
;;; color.
(defglobal *fp-categories* '(("Lisp" "yellow")
                             ("Foreign" "purple")
                             ("Idle" "grey")
                             ("GC" "orange")))
(defconstant +fp-gc-category+ 3)

(defun emit-fp-func-category (func)
  (json-number
   (ecase (fp-func-kind func)
     (:lisp 0)
     (:foreign 1)
     (:idle 2))))

;;; The schemas of our types of markers. The Firefox Profiler's stack chart
;;; can show those of type UserTiming above the stacks.
(defun write-fp-marker-schemas ()
  (json-array
    (flet ((schema (name label description table-label display fields)
             (json-object
               (json-property "name" (json-string name))
               (json-property "tooltipLabel" (json-string label))
               (json-property "chartLabel" (json-string label))
               (json-property "tableLabel" (json-string table-label))
               (json-property "description" (json-string description))
               (json-property "display"
                 (json-array (mapc #'json-string display)))
               (json-property "fields"
                 (json-array
                   (loop for (key label format) in fields
                         do (json-object
                              (json-property "key" (json-string key))
                              (json-property "label" (json-string label))
                              (json-property "format" (json-string format)))))))))
      (schema "GC" "GC"
              "A garbage collection. All Lisp threads stop, and no samples are taken."
              "{marker.data.freed} freed by {marker.data.thread}"
              '("marker-chart" "marker-table" "timeline-overview")
              '(("generation" "Requested generation" "integer")
                ("freed" "Freed" "bytes")
                ("before" "Heap usage before" "bytes")
                ("after" "Heap usage after" "bytes")
                ("thread" "Ran in thread" "string")))
      (schema "UserTiming" "{marker.data.name}"
              "A call to a function traced with TRACE, or an SB-SPROF:WITH-MARKER form."
              "{marker.data.details}"
              '("marker-chart" "marker-table")
              '(("name" "Name" "string")
                ("details" "Details" "string"))))))

(defun write-fp-marker-data (marker)
  (destructuring-bind (kind thread name start end data) marker
    (declare (ignore start end))
    (json-object
      (ecase kind
        (:gc
         (json-property "type" (json-string "GC"))
         (let ((before (getf data :usage-before))
               (after (getf data :usage-after)))
           (when before
             (json-property "generation" (json-number (getf data :generation)))
             (json-property "freed" (json-number (max 0 (- before after))))
             (json-property "before" (json-number before))
             (json-property "after" (json-number after))))
         (json-property "thread"
           (json-string (or (sb-thread:thread-name thread) "unnamed thread"))))
        ((:trace :user)
         (json-property "type" (json-string "UserTiming"))
         (json-property "entryType" (json-string "measure"))
         (json-property "name" (json-string (fp-marker-name kind name)))
         (json-property "details"
           (json-string (cond ((eq kind :user) "marker")
                              ((getf data :non-local-exit)
                               "traced call, non-local exit")
                              (t "traced call")))))))))

(defun write-fp-markers (markers register-string)
  (json-object
    (json-property "data"
      (json-array (mapc #'write-fp-marker-data markers)))
    (json-property "name"
      (json-array
        (loop for (kind nil name) in markers
              do (json-number (funcall register-string (fp-marker-name kind name))))))
    (json-property "startTime"
      (json-array
        (loop for (nil nil nil start) in markers
              do (json-number (/ start 1000000d0)))))
    (json-property "endTime"
      (json-array
        (loop for (nil nil nil nil end) in markers
              do (if end (json-number (/ end 1000000d0)) (json-null)))))
    ;; 1 is an interval, and 2 the start of one whose end is unknown.
    (json-property "phase"
      (json-array
        (loop for (nil nil nil nil end) in markers
              do (json-number (if end 1 2)))))
    (json-property "category"
      (json-array
        (loop for (kind) in markers
              do (json-number (if (eq kind :gc) +fp-gc-category+ 0)))))
    (json-property "length" (json-number (length markers)))))

;;; How much of the heap was in use over time: when each sample was taken,
;;; and when each GC began and ended. A list of (MS . BYTES), in order.
(defun fp-memory-samples (samples)
  (let ((points '()))
    (map-traces (lambda (thread trace)
                  (declare (ignore thread))
                  (let ((time (trace-wall-time trace))
                        (bytes (trace-heap-usage trace)))
                    (when (and time bytes)
                      (push (cons time bytes) points))))
                samples)
    (loop for (kind nil nil start end data) in (samples-markers samples)
          when (eq kind :gc)
            do (let ((before (getf data :usage-before))
                     (after (getf data :usage-after)))
                 (when before (push (cons start before) points))
                 (when (and end after) (push (cons end after) points))))
    (let ((previous nil))
      (loop for (time . bytes) in (stable-sort (nreverse points) #'< :key #'car)
            for ms = (/ time 1000000d0)
            ;; Times must increase.
            do (when (and previous (<= ms previous))
                 (setq ms (+ previous 1d-6)))
               (setq previous ms)
            collect (cons ms bytes)))))

;;; The counters of the Firefox Profiler: the heap in use, shown with the
;;; process's main thread, or if it has no samples, with the first thread.
(defun write-fp-counters (samples fp-threads)
  (let ((memory (fp-memory-samples samples))
        (main (or (position-if (lambda (fp)
                                 (let ((thread (fp-thread-thread fp)))
                                   (and thread (sb-thread:main-thread-p thread))))
                               fp-threads)
                  0)))
    (json-array
      (when (and memory fp-threads)
        (json-object
          (json-property "name" (json-string "Memory"))
          (json-property "category" (json-string "Memory"))
          (json-property "description"
            (json-string "Bytes of the heap in use, as SB-KERNEL:DYNAMIC-USAGE tells"))
          (json-property "pid" (json-string (princ-to-string (unix-getpid))))
          (json-property "mainThreadIndex" (json-number main))
          (json-property "samples"
            (json-object
              (json-property "time"
                (json-array (loop for (ms) in memory do (json-number ms))))
              ;; What changed since the previous sample.
              (json-property "count"
                (json-array (loop for previous = 0 then bytes
                                  for (nil . bytes) in memory
                                  do (json-number (- bytes previous)))))
              (json-property "length" (json-number (length memory))))))))))

;;; This output format follows the schema defined at
;;; <https://github.com/firefox-devtools/profiler/blob/main/src/types/profile.js>.
(defun export-to-firefox-profiler-json-stream (stream &aux (samples *samples*))
  (stop-profiling)
  (unless samples
    (error "No profiling data to export."))
  (unless (samples-timeline samples)
    (error "Exporting to the Firefox Profiler format requires profiling with ~
            :TIMELINE T."))
  (ensure-sample-data samples)
  (multiple-value-bind (fp-threads skipped) (collect-firefox-profiler-data samples)
    (when (plusp skipped)
      (warn "~D sample~:P lacked timing information and ~:*~[were~;was~:;were~] ~
             not exported." skipped))
    (write-firefox-profiler-json samples fp-threads stream)))

(defun write-firefox-profiler-json (samples fp-threads stream)
  (with-json-output stream
    (json-object
      (json-property "meta"
        (json-object
          (json-property "interval"
            (json-number (* 1000 (samples-sample-interval samples))))
          (json-property "startTime"
            (json-number (samples-start-time samples)))
          (json-property "processType" (json-number 0))
          (json-property "categories"
            (json-array
              (loop for (name color) in *fp-categories*
                    do (json-object
                         (json-property "name" (json-string name))
                         (json-property "color" (json-string color))
                         (json-property "subcategories"
                           (json-array (json-string "Other")))))))
          (json-property "product"
            (json-string (format nil "SBCL ~a" (lisp-implementation-version))))
          (json-property "stackwalk" (json-number 0))
          (json-property "version" (json-number 31))
          (json-property "preprocessedProfileVersion" (json-number 57))
          (json-property "markerSchema" (write-fp-marker-schemas))
          (json-property "sampleUnits"
            (json-object
              (json-property "time" (json-string "ms"))
              (json-property "eventDelay" (json-string "ms"))
              (json-property "threadCPUDelta" (json-string "ns"))))
          (json-property "symbolicationNotSupported" (json-boolean t))
          (json-property "sourceCodeIsNotOnSearchfox" (json-boolean t))
          (json-property "usesOnlyOneStackType" (json-boolean t))
          #+nil
          (json-property "extra"
            (json-array
              (json-object
                (json-property "label" (json-string "the label"))
                (json-property "entries"
                  (json-array
                    (json-object
                      (json-property "label" (json-string "entry"))
                      (json-property "format" (json-string "string"))
                      (json-property "value" (json-string "value"))))))))))
      (json-property "libs" (json-array))
      (json-property "counters" (write-fp-counters samples fp-threads))
      ;; TODO: move string->id to abstraction
      (let ((string-id -1)
            (string->id (make-hash-table :test 'equal))
            (strings nil))
        (flet ((register-string (string)
                 (or (gethash string string->id)
                     (progn
                       (push string strings)
                       (setf (gethash string string->id) (incf string-id))))))
          (register-string "<root>")
          (json-property "threads"
            (json-array
              (let ((argv0 (file-namestring
                            (parse-native-namestring (first *posix-argv*))))
                    (pid (unix-getpid))
                    (n 0))
                (dolist (th fp-threads)
                  (incf n)
                  (json-object
                    (json-property "processType" (json-string "default"))
                    (json-property "processStartupTime" (json-number 0))
                    (json-property "processShutdownTime" (json-null))
                    (json-property "registerTime" (json-number 0))
                    (json-property "unregisterTime" (json-null))
                    (json-property "pausedRanges" (json-array))
                    (json-property "name"
                      (json-string (or (sb-thread:thread-name (fp-thread-thread th))
                                       (format nil "Thread ~D" n))))
                    (json-property "isMainThread"
                      (json-boolean (sb-thread:main-thread-p (fp-thread-thread th))))
                    (json-property "processName" (json-string argv0))
                    (json-property "tid"
                      (json-number (let ((tid (sb-thread::thread-os-tid
                                               (fp-thread-thread th))))
                                     ;; 0 where the OS thread id is unknown
                                     (if (zerop tid) n tid))))
                    (json-property "pid" (json-string (princ-to-string pid)))
                    (json-property "nativeSymbols"
                      (json-object
                        (json-property "libIndex" (json-array))
                        (json-property "address" (json-array))
                        (json-property "name" (json-array))
                        (json-property "functionSize" (json-array))
                        (json-property "length" (json-number 0))))
                    (json-property "frameTable"
                      (json-object
                        (json-property "address"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number -1))))
                        (json-property "inlineDepth"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number 0))))
                        (json-property "category"
                          (json-array
                            (mapc #'emit-fp-func-category (fp-thread-funcs th))))
                        (json-property "subcategory"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number 0))))
                        (json-property "func"
                          (json-array
                            (loop for i from 0
                                  for func in (fp-thread-funcs th)
                                  do (assert (eql i (fp-func-id func)))
                                     (json-number i))))
                        (json-property "nativeSymbol"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-null))))
                        (json-property "innerWindowID"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number 0))))
                        (json-property "line"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-null))))
                        (json-property "column"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-null))))
                        (json-property "length"
                          (json-number (1+ (fp-thread-func-counter th))))))
                    (json-property "funcTable"
                      (json-object
                        (json-property "isJS"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-boolean nil))))
                        (json-property "relevantForJS"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-boolean nil))))
                        (json-property "name"
                          (json-array
                            (dolist (func (fp-thread-funcs th))
                              (json-number (register-string (fp-func-name func))))))
                        (json-property "resource"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number -1))))
                        (json-property "fileName"
                          (json-array
                            (dolist (func (fp-thread-funcs th))
                              (let ((path (fp-func-path func)))
                                (if path
                                    (json-number (register-string path))
                                    (json-null))))))
                        (json-property "lineNumber"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number 0))))
                        (json-property "columnNumber"
                          (json-array
                            (loop repeat (1+ (fp-thread-func-counter th))
                                  do (json-number 0))))
                        (json-property "length"
                          (json-number (1+ (fp-thread-func-counter th))))))
                    (json-property "resourceTable"
                      (json-object
                        (json-property "lib" (json-array))
                        (json-property "name" (json-array))
                        (json-property "host" (json-array))
                        (json-property "type" (json-array))
                        (json-property "length" (json-number 0))))
                    (json-property "stackTable"
                      (json-object
                        (json-property "frame"
                          (json-array
                            (dolist (node (fp-thread-nodes th))
                              (json-number (fp-func-id (fp-node-func node))))))
                        (json-property "prefix"
                          (json-array
                            (dolist (node (fp-thread-nodes th))
                              (let ((parent (fp-node-parent node)))
                                (if parent
                                    (json-number (fp-node-id parent))
                                    (json-null))))))
                        (json-property "length"
                          (json-number (length (fp-thread-nodes th))))))
                    (json-property "showMarkersInTimeline" (json-boolean t))
                    (json-property "markers"
                      (write-fp-markers (fp-thread-markers th) #'register-string))
                    (json-property "samples"
                      (json-object
                        (let ((sample-count (length (fp-thread-samples th))))
                          (json-property "length"
                            (json-number sample-count))
                          (json-property "time"
                            (json-array
                              (loop for (nil time-ms) in (fp-thread-samples th)
                                    do (json-number time-ms))))
                          (json-property "weight" (json-null))
                          (json-property "weightType" (json-string "samples"))
                          (json-property "stack"
                            (json-array
                              (loop for (node . nil) in (fp-thread-samples th)
                                    do (if node
                                           (json-number (fp-node-id node))
                                           (json-null)))))
                          (json-property "eventDelay"
                            (json-array
                              (loop repeat sample-count do (json-null))))
                          (json-property "threadCPUDelta"
                            (json-array
                              (loop for (nil nil cpu-delta-ns) in (fp-thread-samples th)
                                    do (if cpu-delta-ns
                                           (json-number cpu-delta-ns)
                                           (json-null))))))))))))))
        (json-property "shared"
          (json-object
            (json-property "stringArray"
              (json-array
                (mapc #'json-string (reverse strings)))))))))
    (values))

(defun export-to-firefox-profiler-json (destination)
  "Write the most recent profiling data in the Firefox Profiler's
processed profile format to DESTINATION, a stream or a pathname
designator. The result can be loaded at <https://profiler.firefox.com/>.

Requires profiling with :TIMELINE T, the default in :TIME mode.

EXPERIMENTAL: Interface subject to change."
  (if (streamp destination)
      (export-to-firefox-profiler-json-stream destination)
      (with-open-file (stream destination :direction :output :if-exists :supersede)
        (export-to-firefox-profiler-json-stream stream)))
  (values))
