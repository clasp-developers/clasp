;;; TAGS is created (with a shared base subset) by the clasp-layout-tags
;;; system, which this system depends on -- see src/layout-tags/packages.lisp.
;;; This file extends TAGS with this scraper's own C++-macro-tag classes and
;;; utility exports, and defines CSCRAPE -- this system's own package.
;;; Everything in this tree (the scanner/parser/name-resolution/code-generator
;;; layer in foundation/parse/tags/extract-tags/sif-file/conditions/sourcepos/
;;; interpret-tags/format/csubst/code-generator, and the per-file-scrape-then-
;;; merge pipeline in pending/phase1/phase2/scraper) lives in CSCRAPE -- there
;;; is no separate package for the newer per-file pipeline; it was split out
;;; as SCRAPER2 for a while during development (to allow side-by-side A/B
;;; testing against the single-global-pass predecessor this replaced) and
;;; merged back in once that predecessor was gone for good.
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
