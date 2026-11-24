;;; TAGS is created (with a shared base subset) by the clasp-layout-tags
;;; system, which this system depends on -- see src/layout-tags/packages.lisp.
;;; This file extends TAGS with the same C++-macro-tag classes and utility
;;; exports src/scraper/packages.lisp does, and defines CSCRAPE and SCRAPER2 --
;;; this system's own packages, independent of clasp-scraper.
;;;
;;; CSCRAPE here is a deliberate, maintained-by-hand fork of
;;; src/scraper/packages.lisp (and the rest of src/scraper/*.lisp -- see
;;; clasp-scraper2.asd for the full component list): clasp-scraper2 does not
;;; depend on clasp-scraper at all, so it can be loaded standalone without
;;; pulling in the original scraper system.  The cost is that the two copies
;;; can drift: a fix to src/scraper/*.lisp's shared logic (parsing, name
;;; resolution, code generation) does not automatically apply here, and vice
;;; versa.  Unlike CSCRAPE, the TAGS-package exports below target the single
;;; shared TAGS package on purpose (see tags.lisp in this directory) -- the
;;; same tag-class names clasp-scraper's own tags.lisp exports.  The two
;;; systems are not expected to be loaded in the same Lisp image (both define
;;; the same TAGS:*TAG-HANDLERS*/*TAG-CODES* dispatch tables via DEFPARAMETER,
;;; so whichever loads second wins and the first's handlers are lost); this
;;; is a known, accepted limitation, not an oversight.
;;;
;;; Extending TAGS uses plain EXPORT rather than a second DEFPACKAGE, for the
;;; same reason src/scraper/packages.lisp does: DEFPACKAGE treats its :export
;;; list as the complete specification of a package's exports, so a second
;;; call that omits clasp-layout-tags' own exports (#:tag, #:source-tag,
;;; #:forwards-tag, #:write-sif-file/#:read-sif-file, #:file%/#:line%/
;;; #:character-offset%, #:identifier/#:source-pos, the static-analyzer tag
;;; exports) would trigger SBCL's package-variance warning.  Plain EXPORT
;;; calls are purely additive and have no such "complete specification"
;;; semantics.

(defpackage "CSCRAPE"
  (:use :cl)
  (:import-from #:alexandria
                #:define-constant
                #:starts-with-subseq)
  (:import-from #:tags
                #:write-sif-file
                #:read-sif-file)
  (:export
   #:+begin-tag+
   #:+end-tag+
   #:buffer-stream
   #:buffer
   #:search-for-element
   #:skip-char
   #:search-for-character
   #:search-for-whitespace
   #:read-string-to-character
   #:read-string-to-white-space
   #:next-tag-name
   #:read-string-to-tag
   #:gather-source-files
   #:generate-sif
   #:generate-headers
   #:extract-function-name-from-signature
   #:maybe-remove-one-prefix-from-start
   #:extract-class-method-name-from-signature
   #:extract-method-name-from-signature
   #:extract-method-name-from-pointer
   #:packaged-class-name
   #:extract-function-name-from-pointer
   #:magic-name
   #:lispify-symbol-name))

(in-package "TAGS")

(export '(*tag-handlers*
          tag-code
          unknown-tag
          handler-code
          cl-initializer-tag
          cl-expose-tag
          cl-terminator-tag
          cl-pregcstartup-tag
          lisp-base-tag
          lisp-class-tag
          lisp-internal-class-tag
          lisp-external-class-tag
          cl-begin-enum-tag
          cl-value-enum-tag
          cl-end-enum-tag
          symbol%
          description%
          value%
          base%
          namespace%
          namespace
          class%
          package%
          c++-class%
          class-symbol%
          name-base-tag
          cl-name-tag
          cl-lispify-name-tag
          packaged-name
          internal-code-tag
          external-code-tag
          package-use-tag
          gc-managed-type-tag
          package-shadow-tag
          package-nickname-tag
          cl-pkg-name-tag
          name%
          c++type%
          full-name
          meta-class-tag
          meta-class%
          maybe-meta-class
          cl-lambda-tag
          lambda-list%
          cl-docstring-tag
          cl-docstring-long-tag
          docstring%
          docstring-long%
          cl-unwind-coop-tag
          coop%
          cl-priority-tag
          priority%
          maybe-priority
          cl-declare-tag
          declare-form%
          pointer%
          type%
          class-name%
          method-name%
          cl-defun-tag
          cl-defun-setf-tag
          cl-defmethod-tag
          clasp-defmethod-tag
          cl-def-class-method-tag
          cl-extern-defun-tag
          cl-extern-defmethod-tag
          function-name%
          signature-text%
          symbol-tag
          symbol-internal-tag
          symbol-external-tag
          symbol-shadow-external-tag
          detailed-symbol-external-tag
          symbol-intern-tag
          exported%
          shadow%
          c++-name%
          lisp-name%
          namespace-tag
          class-tag
          namespace-package-association-tag
          package-str%
          maybe-lambda-list
          maybe-docstring
          maybe-docstring-long
          maybe-unwind-coop
          maybe-declare))

(in-package "CSCRAPE")

(defpackage "SCRAPER2"
  (:use :cl)
  (:export
   ;; called from CSCRAPE:GENERATE-SIF/GENERATE-HEADERS in scraper.lisp --
   ;; those two are what koga actually invokes by name; this is where the
   ;; real per-file/merge work happens.
   #:interpret-file-tags
   #:merge-units
   #:read-unit-file
   #:write-unit-file))
