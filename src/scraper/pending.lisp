(in-package :cscrape)

;;; ---------------------------------------------------------------------------
;;; Phase 1 (per source file) output.
;;;
;;; Almost all scraper info is per-translation-unit. For example, to define an
;;; exposed member function with CL_DEFMETHOD, the class must be in scope
;;; (probably #include'd) so all the necessary information is available.
;;; There are two exceptions:
;;;   - classes (PENDING-CLASS): need the analyzer's GC layout data, merged in
;;;     from the analyzer's output, plus cross-file redeclaration dedup.
;;;   - symbols (PENDING-SYMBOL): a symbol can be declared/exported in one file
;;;     and referenced/shadowed in another with no structural link forcing
;;;     co-location, so cross-file dedup (CHECK-SYMBOL-AGAINST-PREVIOUS) is
;;;     unavoidable.
;;;
;;; A third exception: a CL_BEGIN_ENUM's implied variable (PENDING-ENUM-VAR)
;;; needs the same global namespace<->package table pending-symbol does, for
;;; the same reason -- CL_BEGIN_ENUM carries no explicit package argument,
;;; only a C++ namespace that might be associated with a package in some
;;; other file entirely.
;;;
;;; Everything else (enums, gc-managed-types, pregcstartup/initializer/
;;; expose/terminator functions, forwards, package registration) needs no
;;; cross-file data at all and is built into its real, final CSCRAPE object
;;; directly in phase 1 -- phase 2 only needs to merge (dedup) those across
;;; files, not recompute them.

(defclass pending-class ()
  ((primary-tag :initarg :primary-tag :accessor pc-primary-tag)
   (namespace-tag :initarg :namespace-tag :accessor pc-namespace-tag)
   (meta-class-tag :initform nil :initarg :meta-class-tag :accessor pc-meta-class-tag)
   (docstring-tag :initform nil :initarg :docstring-tag :accessor pc-docstring-tag)
   (docstring-long-tag :initform nil :initarg :docstring-long-tag :accessor pc-docstring-long-tag))
  (:documentation "A LISP_CLASS_TAG / LISP_EXTERNAL_CLASS_TAG plus its latched modifiers."))

(defclass pending-symbol ()
  ((primary-tag :initarg :primary-tag :accessor ps-primary-tag))
  (:documentation "A raw TAGS:SYMBOL-TAG (SYMBOL_INTERNAL/EXTERNAL/...).  Needs no local
context at all -- resolving its namespace/package requires the global
namespace<->package tables, so it just passes through to phase 2 unchanged."))

(defclass pending-enum-var ()
  ((file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (character-offset% :initarg :character-offset% :accessor character-offset%)
   (namespace% :initarg :namespace% :accessor namespace%)
   (lisp-name% :initarg :lisp-name% :accessor lisp-name%))
  (:documentation "CL_BEGIN_ENUM's implied variable, raw namespace and raw (unlispified)
name only -- like PENDING-SYMBOL, resolving the namespace to a package
requires the global namespace<->package table, so phase 2 turns this into a
real EXPOSE-DEFPARAMETER once that's available."))

(defclass file-unit ()
  ((source-pathname :initform nil :initarg :source-pathname :accessor unit-source-pathname)
   (functions :initform nil :initarg :functions :accessor unit-functions)
   (methods :initform nil :initarg :methods :accessor unit-methods)
   (class-methods :initform nil :initarg :class-methods :accessor unit-class-methods)
   (classes :initform nil :initarg :classes :accessor unit-classes)
   (symbols :initform nil :initarg :symbols :accessor unit-symbols)
   (enums :initform nil :initarg :enums :accessor unit-enums)
   (gc-managed-types :initform nil :initarg :gc-managed-types :accessor unit-gc-managed-types)
   (pregcstartups :initform nil :initarg :pregcstartups :accessor unit-pregcstartups)
   (initializers :initform nil :initarg :initializers :accessor unit-initializers)
   (exposes :initform nil :initarg :exposes :accessor unit-exposes)
   (terminators :initform nil :initarg :terminators :accessor unit-terminators)
   (forwards :initform nil :initarg :forwards :accessor unit-forwards)
   (package-to-creates :initform nil :initarg :package-to-creates :accessor unit-package-to-creates)
   (package-associations :initform nil :initarg :package-associations :accessor unit-package-associations)
   (defconstant-ints :initform nil :initarg :defconstant-ints :accessor unit-defconstant-ints)
   (defparameters :initform nil :initarg :defparameters :accessor unit-defparameters)
   (enum-vars :initform nil :initarg :enum-vars :accessor unit-enum-vars))
  (:documentation "The complete interpreted contents of one source file -- fully resolved
except for the two genuinely cross-file categories (PENDING-CLASS, PENDING-SYMBOL)
and a method's :CLASS% slot (see the discussion above).  FUNCTIONS holds real
CSCRAPE function objects; METHODS and CLASS-METHODS hold (CLASS-KEY . object)
pairs for phase 2 to attach once classes are merged.  This is what phase 1
(GENERATE-UNIT) writes out, and what phase 2 (GENERATE-HEADERS2) reads back in
and merges across every file."))

;;; ---------------------------------------------------------------------------
;;; Generic CLOS instance <-> s-expression serialization, same idea as
;;; layout-tags's sif-file.lisp's TAG->SEXP/SEXP->TAG (which is itself fully
;;; generic over any CLOS class via closer-mop), just parameterized on our own
;;; package instead of being hardwired to :TAGS.  We reuse it for both our own
;;; PENDING-*/FILE-UNIT classes and for TAGS:* instances nested inside them
;;; (namespace-tag, cl-name-tag, etc.) -- the algorithm doesn't care which
;;; package a class's symbol lives in.

(defun unit-object->sexp (object)
  (if (typep object 'standard-object)
      (let ((cls (type-of object)))
        (cons cls
              (loop for slot in (closer-mop:class-slots (find-class cls))
                    for initargs = (closer-mop:slot-definition-initargs slot)
                    for name = (closer-mop:slot-definition-name slot)
                    when (and initargs (slot-boundp object name))
                      nconc (list (first initargs)
                                  (unit-object->sexp (slot-value object name))))))
      (if (consp object)
          (mapcar #'unit-object->sexp object)
          object)))

(defun sexp->unit-object (sexp)
  (cond
    ((and (consp sexp) (symbolp (car sexp)) (find-class (car sexp) nil))
     (let* ((class-symbol (first sexp))
            (plist (rest sexp)))
       (apply #'make-instance class-symbol
              (loop for (k v) on plist by #'cddr
                    nconc (list k (sexp->unit-object v))))))
    ((consp sexp) (mapcar #'sexp->unit-object sexp))
    (t sexp)))

(defun write-unit-file (unit output)
  (let ((*package* (find-package :cscrape))
        (*print-readably* t)
        (*print-pretty* nil)
        (*print-case* :downcase)
        (*print-circle* nil)
        (*print-length* nil)
        (*print-level* nil))
    (ninja:with-timestamp-preserving-stream (stream output :external-format :utf-8)
      (prin1 (unit-object->sexp unit) stream)
      (terpri stream))))

(defun read-unit-file (input)
  (let ((*package* (find-package :cscrape)))
    (with-open-file (stream input :direction :input :external-format :utf-8)
      (sexp->unit-object (read stream)))))
