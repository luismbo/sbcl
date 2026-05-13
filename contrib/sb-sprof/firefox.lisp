(in-package :sb-sprof)

(defstruct fp-node
  id
  name
  debug-info
  children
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
           (if (and (consp name)
                    (member (first name)
                            '(sb-c::xep sb-c::tl-xep sb-c::&more-processor
                              sb-c::top-level-form
                              sb-c::&optional-processor)))
               (second name)
               name)))
    (typecase info
      (sb-kernel:code-component
       (format nil "~a" info))
      (sb-di::compiled-debug-fun
       (clean-name (sb-di::debug-fun-name info)))
      (sb-di::debug-fun
       (clean-name (sb-di::debug-fun-name info)))
      (symbol
       (string info))
      (t
       (coerce info 'string)))))

(defun find-or-make-fp-node (parent debug-info)
  (let ((name (fp-info-name debug-info)))
    (or (find name
              (fp-node-children parent)
              :key #'fp-node-name
              :test #'equalp)
        (let ((new (make-fp-node :name name
                                 :debug-info debug-info
                                 :parent parent)))
          (push new (fp-node-children parent))
          (values new t)))))

(defun collect-firefox-profiler-data ()
  (let ((threads (make-hash-table))
        (thread->previous-time (make-hash-table))
        (thread->previous-cpu (make-hash-table))
        (discarded 0))
    (dolist (thread (mapcar #'first (samples-sampled-threads *samples*)))
      (let ((fp-thread (make-fp-thread :thread thread)))
        (setf (gethash thread threads) fp-thread)
        (setf (fp-node-func (fp-thread-root-node fp-thread))
              (make-fp-func :id 0 :name "<root>" :kind :foreign))))
    (ensure-sample-data *samples*)
    (flet ((process-sample (thread wall-time-ms cpu-ns trace)
             ;; Firefox Profiler does not tolerate repeated timestamps.
             (let ((repeated (eql (gethash thread thread->previous-time) wall-time-ms)))
               (when repeated
                 (incf discarded))
               (unless repeated
                 (setf (gethash thread thread->previous-time) wall-time-ms)
                 (let ((fp (gethash thread threads)))
                   (when fp
                     (let ((node (fp-thread-root-node fp)))
                       (map-trace-pc-locs
                        (lambda (debug-info pc-offset)
                          (declare (ignore pc-offset))
                          (multiple-value-bind (match new)
                              (find-or-make-fp-node node debug-info)
                            (when new
                              (setf (fp-node-id match) (incf (fp-thread-counter fp)))
                              (push match (fp-thread-nodes fp))
                              (setf (fp-node-func match)
                                    (or (gethash (fp-node-name match) (fp-thread-name->func fp))
                                        (let* ((kind (if (stringp (fp-node-debug-info match))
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
                            (setq node match)))
                        trace)
                       (let* ((previous-cpu (gethash thread thread->previous-cpu))
                              (cpu-delta-ns (when (and cpu-ns previous-cpu)
                                              (- cpu-ns previous-cpu))))
                         (when cpu-ns
                           (setf (gethash thread thread->previous-cpu) cpu-ns))
                         (push (list node wall-time-ms cpu-delta-ns)
                               (fp-thread-samples fp))))))))))
      ;; Use timed samples if available, otherwise fall back to map-traces
      (if (samples-timing-data *samples*)
          (map-timed-samples
           (lambda (thread wall-time-ms cpu-ns trace)
             (process-sample thread wall-time-ms cpu-ns trace))
           *samples*)
          ;; Fallback: no per-sample timing, synthesize from trace order
          (let ((sample-counter 0))
            (error "this doesn't work")
            (map-traces
             (lambda (thread trace)
               (let ((wall-time-ms (* (incf sample-counter) ; XXX: need a sample counter per thread
                                      (samples-sample-interval *samples*)
                                      1000.0)))
                 (process-sample thread wall-time-ms nil trace)))
             *samples*))))
    (values (loop for fp being the hash-values of threads
                  do (setf (fp-thread-samples fp) (nreverse (fp-thread-samples fp)))
                     (setf (fp-thread-funcs fp)
                           (cons (fp-node-func (fp-thread-root-node fp))
                                 (nreverse (fp-thread-funcs fp))))
                     (setf (fp-thread-nodes fp)
                           (cons (fp-thread-root-node fp)
                                 (nreverse (fp-thread-nodes fp))))
                  collect fp)
            discarded)))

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
  ;; XXX: ensure proper number format here instead of using (float x 1.0) in the
  ;; caller.
  (princ x *json-stream*))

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

(defun emit-fp-func-category (func)
  (json-number
   (ecase (fp-func-kind func)
     (:idle 0)
     (:lisp 1)
     (:foreign 2))))

;;; This output format follows the schema defined at
;;; <https://github.com/firefox-devtools/profiler/blob/main/src/types/profile.js>.
(defun export-to-firefox-profiler-json-stream (stream)
  (stop-profiling)
  (with-json-output stream
    (json-object
      (json-property "meta"
        (json-object
          (json-property "interval"
            (json-number (* 1000 (samples-sample-interval *samples*))))
          (json-property "startTime"
            ;; TODO: store profiling time rather than exportation time
            (json-number (* 1000
                            (- (get-universal-time)
                               (encode-universal-time 0 0 0 1 1 1970 0)))))
          (json-property "processType" (json-number 0))
          (json-property "categories"
            (json-array
              (loop for (name color) in '(("Idle" "grey")
                                          ("Lisp" "yellow")
                                          ("Foreign" "purple"))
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
          (json-property "markerSchema" (json-array))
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
                    (tid 0))
                (dolist (th (collect-firefox-profiler-data))
                  (let ()
                    (json-object
                      (json-property "processType" (json-string "default"))
                      (json-property "processStartupTime" (json-number 0))
                      (json-property "processShutdownTime" (json-null))
                      (json-property "registerTime" (json-number 0))
                      (json-property "unregisterTime" (json-null))
                      (json-property "pausedRanges" (json-array))
                      (json-property "name"
                        (json-string (sb-thread:thread-name (fp-thread-thread th))))
                      (json-property "isMainThread"
                        (json-boolean (sb-thread:main-thread-p (fp-thread-thread th))))
                      (json-property "processName" (json-string argv0))
                      (json-property "tid" (json-number (incf tid))) ; XXX: dummy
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
                                (declare (ignore func))
                                (json-null)
                                #+nil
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
                      (json-property "markers"
                        (json-object
                          (json-property "data" (json-array))
                          (json-property "name" (json-array))
                          (json-property "startTime" (json-array))
                          (json-property "endTime" (json-array))
                          (json-property "phase" (json-array))
                          (json-property "category" (json-array))
                          (json-property "length" (json-number 0))))
                      (json-property "samples"
                        (json-object
                          (let ((sample-count (length (fp-thread-samples th))))
                            (json-property "length"
                              (json-number sample-count))
                            (json-property "time"
                              (json-array
                                (loop for (nil time-ms) in (fp-thread-samples th)
                                      do (json-number (float time-ms 1.0)))))
                            (json-property "weight" (json-null))
                            (json-property "weightType" (json-string "samples"))
                            (json-property "stack"
                              (json-array
                                (loop for (node . nil) in (fp-thread-samples th)
                                      do (json-number (fp-node-id node)))))
                            (json-property "eventDelay"
                              (json-array
                                (loop repeat sample-count do (json-null))))
                            (json-property "threadCPUDelta"
                              (json-array
                                (loop for (nil nil cpu-delta-ns) in (fp-thread-samples th)
                                      do (if cpu-delta-ns
                                             (json-number (float cpu-delta-ns 1.0))
                                             (json-null)))))))))))))))
        (json-property "shared"
          (json-object
            (json-property "stringArray"
              (json-array
                (mapc #'json-string (reverse strings)))))))))
    (values))

(defun export-to-firefox-profiler-json (path)
  (with-open-file (stream path :direction :output :if-exists :supersede)
    (export-to-firefox-profiler-json-stream stream)))
