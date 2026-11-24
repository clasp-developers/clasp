(in-package :scraper2)

;;; ---------------------------------------------------------------------------
;;; Phase 1 (per source file) output.
;;;
;;; Most of what the old INTERPRET-TAG dispatch did per tag only needs LOCAL
;;; context: the tag macro's own text, plus whatever modifier tags (docstring,
;;; lambda-list, name override...) are latched directly above it in the same
;;; file, plus the enclosing "namespace X { ... }"/"current class" the file is
;;; nested in at that point.  None of that needs any other source file.
;;;
;;; This used to also defer function/method name resolution (packaged Lisp
;;; name, owning class) on the theory that it needed the global
;;; namespace->package table and/or the global class table.  It doesn't: a
;;; method's CL_DEFMETHOD_TAG et al. always sit in the same preprocessed file
;;; as the LISP_CLASS_TAG for the class they extend (you cannot define an
;;; out-of-line C++ method, or write one in-body, without the full class
;;; definition in scope -- a language guarantee, checked empirically against
;;; every real .sif in the tree: 0 of ~150 qualified ClassName::method(...)
;;; definitions reference a class absent from their own file).  Likewise every
;;; namespace a file actually uses in a real tag has its
;;; NAMESPACE_PACKAGE_ASSOCIATION_TAG in that same file (checked against all
;;; 176 real .sif files, 0 exceptions) -- a strong project convention (every
;;; namespace's association lives in a foundational header pulled in
;;; transitively by anything that uses the namespace), not a language
;;; guarantee, so PACKAGED-NAME is still computed defensively: if some future
;;; namespace violates the convention, PACKAGED-NAME's own "couldn't find
;;; package" error fires immediately in phase 1 against the file that
;;; violated it, rather than silently deferring to a phase that can't localize
;;; the mistake.
;;;
;;; So phase 1 builds the real, final CSCRAPE function/method objects directly
;;; -- everything except a method's :CLASS% slot, which must point at the
;;; single canonical class object phase 2 produces for that class-key (that
;;; object's identity is genuinely global: its GC layout "kind" data comes
;;; from the separate static analyzer, and the same class can be redeclared,
;;; not always identically, via #include in many files -- see the dedup/merge
;;; logic in phase2.lisp's MERGE-CLASS, unchanged here).  A method is captured
;;; as (CLASS-KEY object) (a 2-element list, not a dotted pair -- the generic
;;; serializer below only round-trips proper lists); phase 2 just looks
;;; CLASS-KEY up once the classes are merged and attaches it -- no
;;; re-parsing, no re-resolving names.
;;;
;;; Two categories remain genuinely cross-file and stay deferred as "pending"
;;; records exactly as before:
;;;   - classes (PENDING-CLASS): need the analyzer's GC layout data, merged in
;;;     from a wholly separate tool's output, plus cross-file redeclaration
;;;     dedup.
;;;   - symbols (PENDING-SYMBOL): a symbol can be declared/exported in one file
;;;     and referenced/shadowed in another with no structural link forcing
;;;     co-location, so cross-file dedup (CHECK-SYMBOL-AGAINST-PREVIOUS) is
;;;     unavoidable.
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
   (package-associations :initform nil :initarg :package-associations :accessor unit-package-associations))
  (:documentation "The complete interpreted contents of one source file -- fully resolved
except for the two genuinely cross-file categories (PENDING-CLASS, PENDING-SYMBOL)
and a method's :CLASS% slot (see the discussion above).  FUNCTIONS holds real
CSCRAPE function objects; METHODS and CLASS-METHODS hold (CLASS-KEY . object)
pairs for phase 2 to attach once classes are merged.  This is what phase 1
(GENERATE-UNIT) writes out, and what phase 2 (GENERATE-HEADERS2) reads back in
and merges across every file."))

;;; ---------------------------------------------------------------------------
;;; Generic CLOS instance <-> s-expression serialization, same idea as
;;; src/scraper/sif-file.lisp's TAG->SEXP/SEXP->TAG (which is itself fully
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
  (let ((*package* (find-package :scraper2))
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
  (let ((*package* (find-package :scraper2)))
    (with-open-file (stream input :direction :input :external-format :utf-8)
      (sexp->unit-object (read stream)))))
