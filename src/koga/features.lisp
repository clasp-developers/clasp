(in-package #:koga)

;;;; Computes the contents of generated/features.sexp, which reflects the *features*
;;;; of primitive Lisp and which are accessible during the Lisp build.
;;;; Most of what compute_features() in src/core/corePackage.cc and
;;;; debugging_configuration() in src/gctools/gcFunctions.cc compute from
;;;; preprocessor macros is really just restating decisions Koga already made when
;;;; it wrote config.h -- so we can compute the same list directly, once per variant,
;;;; without needing a working interpreter yet.

(defun cxx-predefined-macros (configuration)
  "Run CONFIGURATION's C++ compiler with no input and capture its predefined
macros as an alist of (name . value-string). Used only for target properties
that depend on the compiler/libc rather than on any Koga switch -- currently
just the format of `long double`."
  (let ((output (run-program-capture
                  (list* (namestring (cxx configuration))
                         "-E" "-dM" "-x" "c++"
                         (append (split-command-flags (cxxflags configuration))
                                 (split-command-flags *variant-cxxflags*)
                                 (list "/dev/null"))))))
    (loop for line in (and output (split-sequence:split-sequence #\Newline output))
          for tokens = (split-sequence:split-sequence #\Space line :remove-empty-subseqs t)
          when (and (>= (length tokens) 2) (string= (first tokens) "#define"))
            collect (cons (second tokens) (third tokens)))))

(defun long-float-features (configuration macros)
  "Mirror the CLASP_LONG_FLOAT* logic in include/clasp/core/core.h: long floats
are only actually enabled if the target's `long double` format is one of the
two Clasp knows how to represent."
  (when (use-long-float configuration)
    (let ((mant-dig (cdr (assoc "__LDBL_MANT_DIG__" macros :test #'string=))))
      (cond ((equal mant-dig "64") '(:long-float :long-float/binary80))
            ((equal mant-dig "113") '(:long-float :long-float/binary128))
            (t (message :warn "~&Long floats were requested, but this target's `long double` ~
(__LDBL_MANT_DIG__=~a) has no corresponding CLASP representation; disabling long floats."
                        (or mant-dig "unknown"))
               nil)))))

(defun llvm-feature (macros)
  "Match corePackage.cc's (:LLVM <n>) entry, which comes from __clang_major__ at
the point corePackage.cc itself is compiled. We ask the configured compiler
directly instead of trusting llvm-config's version string to agree with it."
  (let ((major (cdr (assoc "__clang_major__" macros :test #'string=))))
    (when major
      (list (intern (format nil "LLVM~a" major) "KEYWORD")))))

(defparameter +debug-feature-accessors+
  '((debug-guard . :debug-guard)
    (debug-guard-backtrace . :debug-guard-backtrace)
    (debug-ensure-valid-object . :debug-ensure-valid-object)
    (debug-fastgf . :debug-fastgf)
    (debug-jit-log-symbols . :jit-log-symbols) ; not a typo: matches gcFunctions.cc
    (debug-long-call-history . :debug-long-call-history)
    (debug-verify-modules . :debug-verify-modules)
    (debug-llvm-optimization-level-0 . :debug-llvm-optimization-level-0)
    (debug-dtrace-lock-probe . :debug-dtrace-lock-probe)
    (debug-monitor . :debug-monitor))
  "Maps a CONFIGURATION accessor to the CL feature debugging_configuration() in
src/gctools/gcFunctions.cc pushes when the macro backing that accessor is
defined.")

(defun debug-features (configuration)
  "The subset of debugging_configuration()'s pushes that are actually reachable:
DEBUG_VERIFY_TRANSFORMATIONS, SANITIZE_MEMORY, and DEBUG_TRACK_ALLOCATIONS are
checked there too, but nothing in Koga (or anywhere else) ever defines those
macros, so they're always absent and intentionally omitted below."
  (list*
   ;; config-header.lisp defines DEBUG_MONITOR_SUPPORT unconditionally (see the
   ;; "ENABLE_BACKTRACE_ARGS" t block); the later, config-driven definition is
   ;; therefore redundant and this feature is always present.
   :debug-monitor-support
   (loop for (accessor . feature) in +debug-feature-accessors+
         when (funcall accessor configuration)
           collect feature)))

(defun compute-build-features (configuration)
  "Compute the feature list for the current variant, mirroring compute_features()
in src/core/corePackage.cc and debugging_configuration() in
src/gctools/gcFunctions.cc.

(features configuration) already supplies :clasp, :common-lisp, :ansi-cl,
:ieee-floating-point, :64-bit, :threads, :unicode, the OS features
(:unix/:bsd/:darwin/:linux/:freebsd), the arch feature (:x86-64/:arm64), and
endianness (:big-endian/:little-endian) -- all filtered from the host SBCL's
own *features*, the same trick config-header.lisp uses for _TARGET_OS_*."
  ;; TAG_BITS is hardcoded to 3 in configure_memory.h with no Koga-side override,
  ;; so :TAG-BITS4 can never actually fire and is intentionally omitted rather than
  ;; faked. So NOTE that if we ever have more tag bits we may need to mark that
  ;; here as well.
  (let ((macros (cxx-predefined-macros configuration)))
    (append
     (features configuration)
     (when (member :unix (features configuration)) '(:os-unix))
     (if *variant-debug* '(:debug-build) '(:release-build))
     (case *variant-gc*
       (:boehm '(:use-boehm))
       (:mmtk '(:use-mmtk)))
     (when *variant-precise* '(:use-precise-gc))
     (when (mpi configuration) '(:use-mpi))
     (when (extensions configuration) '(:extensions))
     (when (use-short-float configuration) '(:short-float :short-float/binary16))
     (long-float-features configuration macros)
     (llvm-feature macros)
     (debug-features configuration))))

(defmethod print-prologue (configuration (name (eql :features-sexp)) output-stream)
  (write (compute-build-features configuration) :stream output-stream))
