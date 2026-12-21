(in-package :sb-manual)

(defsection @statistical-profiler (:title "Statistical Profiler"
                                   :concepts (("profiling," "statistical")))
  "The `SB-SPROF` module, loadable by

      (require :sb-sprof)

  provides an alternate profiler which works by taking samples of the
  program execution at regular intervals, instead of instrumenting
  functions as SB-PROFILE:PROFILE does. You might find `SB-SPROF` more
  useful than the deterministic profiler when profiling functions in the
  `COMMON-LISP` package, SBCL internals, or code where the instrumenting
  overhead is excessive.

  Additionally `SB-SPROF` includes a limited deterministic profiler
  which can be used for reporting the amounts of calls to some functions
  during

  __Example usage:__

      (in-package :cl-user)

      (require :sb-sprof)

      (declaim (optimize speed))

      (defun cpu-test-inner (a i)
        (logxor a
                (* i 5)
                (+ a i)))

      (defun cpu-test (n)
        (let ((a 0))
          (dotimes (i (expt 2 n) a)
            (setf a (cpu-test-inner a i)))))

      ;;;; CPU profiling

      ;;; Take up to 1000 samples of running (CPU-TEST 26), and give a flat
      ;;; table report at the end. Profiling will end one the body has been
      ;;; evaluated once, whether or not 1000 samples have been taken.
      (sb-sprof:with-profiling (:max-samples 1000
                                :report :flat
                                :loop nil)
        (cpu-test 26))

      ;;; Record call counts for functions defined on symbols in the CL-USER
      ;;; package.
      (sb-sprof:profile-call-counts \"CL-USER\")

      ;;; Take 1000 samples of running (CPU-TEST 24), and give a flat
      ;;; table report at the end. The body will be re-evaluated in a loop
      ;;; until 1000 samples have been taken. A sample count will be printed
      ;;; after each iteration.
      (sb-sprof:with-profiling (:max-samples 1000
                                :report :flat
                                :loop t
                                :show-progress t)
        (cpu-test 24))

      ;;;; Allocation profiling

      (defun foo (&rest args)
        (mapcar (lambda (x) (float x 1d0)) args))

      (defun bar (n)
        (declare (fixnum n))
        (apply #'foo (loop repeat n collect n)))

      (sb-sprof:with-profiling (:max-samples 10000
                                :mode :alloc
                                :report :flat)
        (bar 1000))

  __Output:__

  The flat report format will show a table of all functions that the
  profiler encountered on the call stack during sampling, ordered by
  the number of samples taken while executing that function.

                 Self        Total        Cumul
        Nr  Count     %  Count     %  Count     %    Calls  Function
      ------------------------------------------------------------------------
         1     69  24.4     97  34.3     69  24.4 67108864  CPU-TEST-INNER
         2     64  22.6     64  22.6    133  47.0        -  SB-VM::GENERIC-+
         3     39  13.8    256  90.5    172  60.8        1  CPU-TEST
         4     31  11.0     31  11.0    203  71.7        -  SB-KERNEL:TWO-ARG-XOR

  For each function, the table will show three absolute and relative
  sample counts. The `Self` column shows samples taken while directly
  executing that function. The `Total` column shows samples taken
  while executing that function or functions called from it (sampled
  to a platform-specific depth). The `Cumul` column shows the sum of
  all `Self` columns up to and including that line in the table.

  Additionally the `Calls` column will record the amount of calls that
  were made to the function during the profiling run. This value will
  only be reported for functions that have been explicitly marked for
  call counting with SB-SPROF:PROFILE-CALL-COUNTS.

  The profiler also hooks into the disassembler such that instructions
  which have been sampled are annotated with their relative frequency
  of sampling. This information is not stored across different
  sampling runs.

      ;      6CF:       702E             JO L4              ; 6/242 samples
      ;      6D1:       D1E3             SHL EBX, 1
      ;      6D3:       702A             JO L4
      ;      6D5: L2:   F6C303           TEST BL, 3         ; 2/242 samples
      ;      6D8:       756D             JNE L8
      ;      6DA:       8BC3             MOV EAX, EBX       ; 5/242 samples
      ;      6DC: L3:   83F900           CMP ECX, 0         ; 4/242 samples

  __Platform support__

  Allocation profiling is only supported on SBCL builds that use the
  @GENERATIONAL-GC. Tracking of call stacks at a depth of more than
  two levels is only supported on x86 and x86-64.

  On Windows, x86-64 and arm64 are supported, in `:TIME` mode, which
  is the default there, and in `:ALLOC` mode. Instead of being sent a
  signal, each profiled thread is briefly suspended while its stack is
  walked, foreign frames included. On arm64, though, a sample taken in
  an alien callback leaves out the foreign frames that called the
  callback. Foreign functions are named after the symbols that DbgHelp
  can find for them, which may be just the functions that their modules
  export. Threads' CPU time, which the Firefox Profiler shows, advances
  in clock ticks of around 15ms.

  __Firefox Profiler__

  Profiles recorded with `:TIMELINE` `T`, the default in `:TIME`
  mode, can be exported with SB-SPROF:EXPORT-TO-FIREFOX-PROFILER-JSON
  and loaded into the [Firefox Profiler](https://profiler.firefox.com/),
  which shows each thread's samples on a shared timeline along with
  its CPU usage, call tree, flame graph and stack chart.

      (sb-sprof:with-profiling (:mode :time)
        (cpu-test 26))

      (sb-sprof:export-to-firefox-profiler-json \"/tmp/profile.json\")

  __Markers__

  Samples don't tell when something began and ended, and none are taken
  during garbage collection, which stops every thread. So profiling also
  records _markers_, named time intervals:

  - garbage collections;

  - calls to functions traced with TRACE, whatever their `:REPORT`
    option. With `:REPORT` `NIL`, they are recorded but not printed;

  - code in SB-SPROF:WITH-MARKER forms.

  The Firefox Profiler shows them in its marker chart and marker table,
  and, with \"Show user timing\" selected, shows all but garbage
  collections above the stacks of its stack chart. SB-SPROF:MAP-MARKERS
  gives access to them.

      (trace cpu-test :report nil)

      (sb-sprof:with-profiling (:mode :time)
        (sb-sprof:with-marker (\"warm up\")
          (cpu-test 20))
        (cpu-test 26))

  __Macros__"
  (sb-sprof:with-profiling macro)
  (sb-sprof:with-sampling macro)
  (sb-sprof:with-marker macro)
  "__Functions__"
  (sb-sprof:map-traces function)
  (sb-sprof:trace-wall-time function)
  (sb-sprof:trace-cpu-time function)
  (sb-sprof:trace-heap-usage function)
  (sb-sprof:sample-pc function)
  (sb-sprof:map-markers function)
  (sb-sprof:report function)
  (sb-sprof:reset function)
  (sb-sprof:start-profiling function)
  (sb-sprof:stop-profiling function)
  (sb-sprof:export-to-firefox-profiler-json function)
  (sb-sprof:start-sampling function)
  (sb-sprof:stop-sampling function)
  (sb-sprof:profile-call-counts function)
  (sb-sprof:unprofile-call-counts function)
  "__Variables__"
  (sb-sprof:*max-samples* variable)
  (sb-sprof:*report-sort-by* variable)
  (sb-sprof:*report-sort-order* variable)
  (sb-sprof:*sample-interval* variable)
  (sb-sprof:*sampling-mode* variable)
  "__Credits__

  `SB-SPROF` is an SBCL port, with enhancements, of Gerd Moellmann's
  statistical profiler for CMUCL.")
