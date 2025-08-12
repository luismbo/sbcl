;;;; Graph-based reports for the statistical profiler
;;;;
;;;; Copyright (C) 2003 Gerd Moellmann <gerd.moellmann@t-online.de>
;;;; All rights reserved.

(in-package #:sb-sprof)


;;;; Graph Utilities

(defstruct (vertex (:constructor make-vertex)
                   (:constructor make-scc (scc-vertices edges)))
  (visited     nil :type boolean)
  (root        nil :type (or null vertex))
  (dfn           0 :type fixnum)
  (edges        () :type list)
  (scc-vertices () :type list))

(defstruct edge
  (vertex (sb-impl::missing-arg) :type vertex))

(defstruct graph
  (vertices () :type list))

(declaim (inline scc-p))
(defun scc-p (vertex)
  (not (null (vertex-scc-vertices vertex))))

(defmacro do-vertices ((vertex graph &optional predicate)
                       &body body)
  `(dolist (,vertex ,(if predicate
                         `(stable-sort (copy-list (graph-vertices ,graph))
                                       ,predicate)
                         `(graph-vertices ,graph)))
     ,@body))

(defmacro do-edges ((edge edge-to vertex) &body body)
  `(dolist (,edge (vertex-edges ,vertex))
     (let ((,edge-to (edge-vertex ,edge)))
       ,@body)))

(defun self-cycle-p (vertex)
  (do-edges (e to vertex)
    (when (eq to vertex)
      (return t))))

(defun map-vertices (fn vertices)
  (dolist (v vertices)
    (setf (vertex-visited v) nil))
  (dolist (v vertices)
    (unless (vertex-visited v)
      (funcall fn v))))

;;; Eeko Nuutila, Eljas Soisalon-Soininen, around 1992.  Improves on
;;; Tarjan's original algorithm by not using the stack when processing
;;; trivial components.  Trivial components should appear frequently
;;; in a call-graph such as ours, I think.  Same complexity O(V+E) as
;;; Tarjan.
(defun strong-components (vertices)
  (let ((in-component (make-array (length vertices)
                                  :element-type 'boolean
                                  :initial-element nil))
        (stack ())
        (components ())
        (dfn -1))
    (labels ((min-root (x y)
               (let ((rx (vertex-root x))
                     (ry (vertex-root y)))
                 (if (< (vertex-dfn rx) (vertex-dfn ry))
                     rx
                     ry)))
             (in-component (v)
               (aref in-component (vertex-dfn v)))
             ((setf in-component) (in v)
               (setf (aref in-component (vertex-dfn v)) in))
             (vertex-> (x y)
               (> (vertex-dfn x) (vertex-dfn y)))
             (visit (v)
               (setf (vertex-dfn v) (incf dfn)
                     (in-component v) nil
                     (vertex-root v) v
                     (vertex-visited v) t)
               (do-edges (e w v)
                 (unless (vertex-visited w)
                   (visit w))
                 (unless (in-component w)
                   (setf (vertex-root v) (min-root v w))))
               (if (eq v (vertex-root v))
                   (loop while (and stack (vertex-> (car stack) v))
                      as w = (pop stack)
                      collect w into this-component
                      do (setf (in-component w) t)
                      finally
                        (setf (in-component v) t)
                        (push (cons v this-component) components))
                   (push v stack))))
      (map-vertices #'visit vertices)
      components)))

;;; Given a dag as a list of vertices, return the list sorted
;;; topologically, children first.
(defun topological-sort (dag)
  (let ((sorted ())
        (dfn -1))
    (labels ((rec-sort (v)
               (setf (vertex-visited v) t)
               (setf (vertex-dfn v) (incf dfn))
               (dolist (e (vertex-edges v))
                 (unless (vertex-visited (edge-vertex e))
                   (rec-sort (edge-vertex e))))
               (push v sorted)))
      (map-vertices #'rec-sort dag)
      (nreverse sorted))))

;;; Reduce graph G to a dag by coalescing strongly connected components
;;; into vertices.  Sort the result topologically.
(defun reduce-graph (graph &optional (scc-constructor #'make-scc))
  (sb-int:collect ((sccs) (trivial))
    (dolist (c (strong-components (graph-vertices graph)))
      (if (or (cdr c) (self-cycle-p (car c)))
          (sb-int:collect ((outgoing))
            (dolist (v c)
              (do-edges (e w v)
                (unless (member w c)
                  (outgoing e))))
            (sccs (funcall scc-constructor c (outgoing))))
          (trivial (car c))))
    (dolist (scc (sccs))
      (dolist (v (trivial))
        (do-edges (e w v)
          (when (member w (vertex-scc-vertices scc))
            (setf (edge-vertex e) scc)))))
    (setf (graph-vertices graph)
          (topological-sort (nconc (sccs) (trivial))))))


;;;; Call graph

(deftype address ()
  "Type used for addresses, for instance, program counters,
   code start/end locations etc."
  `(unsigned-byte ,sb-vm:n-machine-word-bits))

;;; A call graph.  Vertices are NODE structures, edges are CALL
;;; structures.
(defstruct (call-graph (:include graph)
                       (:constructor %make-call-graph))
  ;; the value of *SAMPLE-INTERVAL* or *ALLOC-INTERVAL* at the time
  ;; the graph was created (depending on the current allocation mode)
  (sample-interval (sb-impl::missing-arg) :type (real (0)))
  ;; the sampling-mode that was used for the profiling run
  (sampling-mode   (sb-impl::missing-arg) :type sampling-mode)
  ;; number of samples taken
  (nsamples        (sb-impl::missing-arg) :type sb-int:index)
  ;; threads that have been sampled
  (sampled-threads '()                    :type list)
  ;; sample count for samples not in any function
  (elsewhere-count (sb-impl::missing-arg) :type sb-int:index))

(defmethod print-object ((call-graph call-graph) stream)
  (print-unreadable-object (call-graph stream :type t :identity t)
    (format stream "~d samples" (call-graph-nsamples call-graph))))

;;; Used by SLIME
(defun call-graph-flat-nodes (graph)
  (graph-vertices graph))

;;; A node in a call graph, representing a function that has been
;;; sampled.  The edges of a node are CALL structures that represent
;;; functions called from a given node.
(defstruct (node (:include vertex)
                 (:constructor %make-node))
  ;; A numeric label for the node.  The most frequently called function
  ;; gets label 1.  This is just for identification purposes in the
  ;; profiling report.
  (index 0 :type fixnum)
  ;; Start and end address of the function's code. Depending on the
  ;; debug-info, this might be either as absolute addresses for things
  ;; that won't move around in memory, or as relative offsets from
  ;; some point for things that might move.
  (start-pc-or-offset 0 :type address)
  (end-pc-or-offset 0 :type address)
  ;; the name of the function
  (name nil :type t)
  ;; sample count for this function
  (count 0 :type fixnum)
  ;; count including time spent in functions called from this one
  (accrued-count 0 :type fixnum)
  ;; the debug-info that this node was created from
  (debug-info nil :type t)
  ;; list of NODEs for functions calling this one
  (callers () :type list)
  ;; the call count for the function that corresponds to this node (or NIL
  ;; if call counting wasn't enabled for this function)
  (call-count nil :type (or null integer)))

(defun node-all-callers (node)
  (let ((seen   (make-hash-table :test #'eq))
        (result '()))
    (labels ((rec (current)
               (unless (or (eq current node)
                           (gethash current seen))
                 (setf (gethash current seen) t)
                 (push current result)
                 (map nil #'rec (node-callers current)))))
      (map nil #'rec (node-callers node)))
    result))

(defun in-caller-closure-p (caller called)
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((rec (current)
               (cond ((eq current caller)
                      (return-from in-caller-closure-p t))
                     ((or (eq current called)
                          (gethash current seen)))
                     (t
                      (setf (gethash current seen) t)
                      (map nil #'rec (node-callers current))))))
      (map nil #'rec (node-callers called)))
    nil))

(defmethod print-object ((node node) stream)
  (print-unreadable-object (node stream :type t :identity t)
    (format stream "~s [~d] ~:D sample~:P"
            (node-name node)
            (node-index node)
            (node-count node))))

;;; A cycle in a call graph.  The functions forming the cycle are
;;; found in the SCC-VERTICES slot of the VERTEX structure.
(defstruct (cycle (:include node)))

;;; An edge in a call graph.  EDGE-VERTEX is the function being
;;; called.
(defstruct (call (:include edge)
                 (:constructor make-call (vertex)))
  ;; number of times the call was sampled
  (count 1 :type sb-int:index))

(defmethod print-object ((call call) stream)
  (print-unreadable-object (call stream :type t :identity t)
    (format stream "~s [~d]" (node-name (call-vertex call))
            (node-index (call-vertex call)))))


;;; Graph construction

;;; One function can have more than one COMPILED-DEBUG-FUNCTION with
;;; the same name.  Reduce the number of calls to Debug-Info by first
;;; looking for a given PC in a red-black tree.  If not found in the
;;; tree, get debug info, and look for a node in a hash-table by
;;; function name.  If not found in the hash-table, make a new node.

;;; Make a NODE for debug-info INFO.
(defun make-node (info)
  (flet ((clean-name (name)
           (if (and (consp name)
                    (member (first name)
                            '(sb-c::xep sb-c::tl-xep sb-c::&more-processor
                              sb-c::top-level-form
                              sb-c::&optional-processor)))
               (second name)
               name)))
    (typecase info
      (sb-kernel::code-component
       (multiple-value-bind (start end)
           (code-bounds info)
         (values
          (%make-node :name (format nil "~a" info)
                      :debug-info info
                      :start-pc-or-offset start
                      :end-pc-or-offset end)
          info)))
      (sb-di::compiled-debug-fun
       (let* ((name (sb-di::debug-fun-name info))
              (cdf (sb-di::compiled-debug-fun-compiler-debug-fun info))
              (start-offset (sb-c::compiled-debug-fun-start-pc cdf))
              (end-offset (sb-c::compiled-debug-fun-elsewhere-pc cdf))
              (component (sb-di::compiled-debug-fun-component info)))
         ;; Call graphs are mostly useless unless we somehow
         ;; distinguish a gazillion different (LAMBDA ())'s.
         (when (equal name '(lambda ()))
           (setf name (format nil "~a in ~a" name component)))
         (values (%make-node :name (clean-name name)
                             :debug-info info
                             :start-pc-or-offset start-offset
                             :end-pc-or-offset end-offset)
                 component)))
      (sb-di::debug-fun
       (%make-node :name (clean-name (sb-di::debug-fun-name info))
                   :debug-info info))
      (symbol
       (%make-node :name (string info)
                   :debug-info sb-fasl:*assembler-routines*))
      (t
       (%make-node :name (coerce info 'string)
                   :debug-info info)))))

(defvar *name->node*)

(defmacro with-lookup-tables (() &body body)
  `(let ((*name->node* (make-hash-table :test 'equal)))
     ,@body))

;;; Find or make a new node for INFO.  Value is the NODE found or
;;; made; NIL if not enough information exists to make a NODE for INFO.
(defun lookup-node (info)
  (when info
    (multiple-value-bind (new key)
        (make-node info)
      (when (eql (node-name new) 'call-counter)
        (return-from lookup-node (values nil nil)))
      (let* ((key (cons (node-name new) key))
             (found (gethash key *name->node*)))
        (cond (found
               (setf (node-start-pc-or-offset found)
                     (min (node-start-pc-or-offset found)
                          (node-start-pc-or-offset new)))
               (setf (node-end-pc-or-offset found)
                     (max (node-end-pc-or-offset found)
                          (node-end-pc-or-offset new)))
               found)
              (t
               (let ((call-count-info (gethash (node-name new)
                                               *encapsulations*)))
                 (when call-count-info
                   (setf (node-call-count new)
                         (car call-count-info))))
               (setf (gethash key *name->node*) new)
               new))))))

;;; Return a list of all nodes created by LOOKUP-NODE.
(defun collect-nodes ()
  (loop for node being the hash-values of *name->node*
     collect node))

;;; Value is a CALL-GRAPH for the current contents of *SAMPLES*.
(defun make-call-graph-1 (max-depth)
  (let ((elsewhere-count 0))
    (with-lookup-tables ()
      (map-traces
       (lambda (thread time trace #+win32 run-time)
         (declare (ignore thread time run-time))
         (let ((visited-nodes '())
               (depth 0)
               (caller nil))
           (block calls
             (map-trace-samples
              (lambda (debug-info pc-offset)
                (declare (ignore pc-offset))
                (when (> depth max-depth)
                  (return-from calls))
                (let ((callee (lookup-node debug-info)))
                  (when (and callee caller)
                    (let ((call (find callee (node-edges caller)
                                      :key #'call-vertex)))
                      (pushnew caller (node-callers callee))
                      (if call
                          (unless (member caller visited-nodes)
                            (incf (call-count call)))
                          (push (make-call callee)
                                (node-edges caller)))))
                  (when (and caller (not (member caller visited-nodes
                                                 :test #'eq)))
                    (incf (node-accrued-count caller))
                    (push caller visited-nodes))
                  (incf depth)
                  (setf caller callee)))
              trace))
           (cond
             (caller
              (incf (node-count caller))
              (incf (node-accrued-count caller)))
             (t
              (incf elsewhere-count)))))
       *samples*)
      (let ((sorted-nodes (sort (collect-nodes) #'> :key #'node-count)))
        (loop for node in sorted-nodes and i from 1 do
             (setf (node-index node) i))
        (%make-call-graph :nsamples (samples-trace-count *samples*)
                          :sample-interval (if (eq (samples-mode *samples*)
                                                   :alloc)
                                               (samples-alloc-interval *samples*)
                                               (samples-sample-interval *samples*))
                          :sampling-mode (samples-mode *samples*)
                          :sampled-threads (samples-sampled-threads *samples*)
                          :elsewhere-count elsewhere-count
                          :vertices sorted-nodes)))))

;;; Reduce CALL-GRAPH to a dag, creating CYCLE structures for call
;;; cycles.
(defun reduce-call-graph (call-graph)
  (let ((cycle-no 0))
    (flet ((make-one-cycle (vertices edges)
             (let* ((name (format nil "<Cycle ~d>" (incf cycle-no)))
                    (count (loop for v in vertices sum (node-count v))))
               (make-cycle :name name
                           :index cycle-no
                           :count count
                           :scc-vertices vertices
                           :edges edges))))
      (reduce-graph call-graph #'make-one-cycle))))

;;; For all nodes in CALL-GRAPH, compute times including the time
;;; spent in functions called from them.  Note that the call-graph
;;; vertices are in reverse topological order, children first, so we
;;; will have computed accrued counts of called functions before they
;;; are used to compute accrued counts for callers.
(defun compute-accrued-counts (call-graph)
  (do-vertices (from call-graph)
    (setf (node-accrued-count from) (node-count from))
    (do-edges (call to from)
      (incf (node-accrued-count from)
            (round (* (/ (call-count call) (node-count to))
                      (node-accrued-count to)))))))

;;; Return a CALL-GRAPH structure for the current contents of
;;; *SAMPLES*.  The result contain a list of nodes sorted by self-time
;;; in the FLAT-NODES slot, and a dag in VERTICES, with call cycles
;;; reduced to CYCLE structures.
(defun make-call-graph (max-depth)
  (stop-profiling)
  (show-progress "~&Computing call graph ")
  (let ((call-graph (without-gcing (make-call-graph-1 max-depth))))
    (show-progress "~&Finding cycles")
    #+nil
    (reduce-call-graph call-graph)
    (show-progress "~&Propagating counts")
    #+nil
    (compute-accrued-counts call-graph)
    call-graph))

(defstruct tree-node
  name
  debug-info
  children
  (count 0)
  (accrued-count 0))

(defmethod print-object ((node tree-node) stream)
  (print-unreadable-object (node stream :type t :identity t)
    (format stream "~a children:~a count:~a accrued-count:~a"
            (tree-node-name node)
            (length (tree-node-children node))
            (tree-node-count node)
            (tree-node-accrued-count node))))

(defun debug-info-name (info)
  (flet ((clean-name (name)
           (if (and (consp name)
                    (member (first name)
                            '(sb-c::xep sb-c::tl-xep sb-c::&more-processor
                              sb-c::top-level-form
                              sb-c::&optional-processor)))
               (second name)
               name)))
    (typecase info
      (sb-kernel::code-component
       (format nil "~a" info))
      (sb-di::compiled-debug-fun
       (let* ((name (sb-di::debug-fun-name info))
              (component (sb-di::compiled-debug-fun-component info)))
         ;; Call graphs are mostly useless unless we somehow
         ;; distinguish a gazillion different (LAMBDA ())'s.
         (when (equal name '(lambda ()))
           (setf name (format nil "~a in ~a" name component)))
         (clean-name name)))
      (sb-di::debug-fun
       (clean-name (sb-di::debug-fun-name info)))
      (symbol
       info)
      (t
       (coerce info 'string)))))

(defun find-or-make-tree-node (parent debug-info)
  (let ((name (debug-info-name debug-info)))
    (or (find name
              (tree-node-children parent)
              :key #'tree-node-name
              :test #'equalp)
        (let ((new (make-tree-node :name name
                                   :debug-info debug-info)))
          (push new (tree-node-children parent))
          (values new t)))))

(defun make-call-tree-1 ()
  (let ((root (make-tree-node :name "<root>")))
    (map-traces
     (lambda (thread time trace #+win32 run-time)
       (declare (ignore thread time run-time))
       (incf (tree-node-accrued-count root))
       (let ((node root))
         (map-trace-samples
          (lambda (debug-info pc-offset)
            (declare (ignore pc-offset))
            (setq node (find-or-make-tree-node node debug-info))
            (incf (tree-node-accrued-count node)))
          trace)
         (incf (tree-node-count node))))
     *samples*)
    root))

(defun make-call-tree ()
  (stop-profiling)
  (show-progress "~&Computing call tree~%")
  (make-call-tree-1))

(defun print-call-tree (root &key (stream *standard-output*))
  (labels ((rec (node depth)
             (loop repeat depth do (write-char #\Space stream))
             (format t "~a: ~a~%" depth node)
             (dolist (child (tree-node-children node))
               (rec child (1+ depth)))))
    (rec root 0)))

;;;; Firefox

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
      ;; XXX: some naming confusion here. This is not an `sb-c::debug-info'
      ;; object.
      (let ((info (fp-node-debug-info node)))
        (typecase info
          (sb-di::compiled-debug-fun
           (let ((debug-info (sb-di::compiled-debug-fun-debug-info info)))
             (when debug-info
               (let ((source (sb-c::debug-info-source debug-info)))
                 (when source
                   (let ((namestring (debug-source-namestring source)))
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

(defun find-or-make-fp-node (parent debug-info)
  (let ((name (debug-info-name debug-info)))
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
        (thread->previous-run-time (make-hash-table))
        (thread->previous-time (make-hash-table))
        (discarded 0))
    (dolist (thread (samples-sampled-threads *samples*))
      (let ((fp-thread (make-fp-thread :thread thread)))
        (setf (gethash thread threads) fp-thread)
        (setf (fp-node-func (fp-thread-root-node fp-thread))
              (make-fp-func :id 0 :name "<root>" :kind :foreign))))
    (map-traces
     (lambda (thread time trace #+win32 run-time)
       ;; XXX: as the sampling rate approaches INTERNAL-TIME-UNITS-PER-SECOND,
       ;; we may sometimes see traces with repeated timestamps. The Firefox
       ;; Profiler does not tolerate this one bit. Discard such traces.
       (let ((repeated (eql (gethash thread thread->previous-time) time)))
         (when repeated
           (incf discarded))
         (unless repeated
           (setf (gethash thread thread->previous-time) time)
           (let ((fp (gethash thread threads)))
             (when fp
               (let ((node (fp-thread-root-node fp)))
                 (map-trace-samples
                  (lambda (debug-info pc-offset)
                    (declare (ignore pc-offset))
                    (multiple-value-bind (match new)
                        (find-or-make-fp-node node debug-info)
                      (when new
                        ;; XXX: move this bookkeeping to `find-or-make-fp-node'
                        (setf (fp-node-id match) (incf (fp-thread-counter fp)))
                        (push match (fp-thread-nodes fp))
                        (setf (fp-node-func match)
                              (or (gethash (fp-node-name match) (fp-thread-name->func fp))
                                  ;; XXX: move to helper function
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
                 (let ((previous-run-time (gethash thread thread->previous-run-time)))
                   (setf (gethash thread thread->previous-run-time) run-time)
                   (push (list node
                               ;; seconds
                               time
                               ;; 100ns units
                               (when previous-run-time
                                 (- run-time previous-run-time)))
                         (fp-thread-samples fp)))))))))
     *samples*)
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
          (json-property "doesNotUseFrameImplementation" (json-boolean t))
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
                      (json-property "pid" (json-number pid))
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
                          (json-property "implementation"
                            (json-array
                              (loop repeat (1+ (fp-thread-func-counter th))
                                    do (json-null))))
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
                                (loop for (nil time) in (fp-thread-samples th)
                                      ;; XXX: use doubles
                                      do (json-number (float (* time 1000) 1.0)))))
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
                                ;; XXX: use proper fp-sample object instead of list
                                (loop for (nil nil run-time-delta) in (fp-thread-samples th)
                                      ;; XXX: use doubles here.
                                      do (if run-time-delta
                                             (json-number (float (* run-time-delta 100) 1.0))
                                             (json-null))))))))))))))
          (json-property "shared"
            (json-object
              (json-property "stringArray"
                (json-array
                  (mapc #'json-string (reverse strings)))))))))
    (values)))

(defun export-to-firefox-profiler-json (path)
  (with-open-file (stream path :direction :output :if-exists :supersede)
    (export-to-firefox-profiler-json-stream stream)))
