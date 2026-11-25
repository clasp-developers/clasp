(in-package :cscrape)

;;; ------------------------------------------------------------
;;;
;;; The declarative data model GENERATE-CODE consumes (EXPOSE-DEFUN,
;;; EXPOSED-CLASS, etc.), plus the handful of genuinely cross-file/shared
;;; algorithms phase1.lisp/phase2.lisp couldn't duplicate and shouldn't:
;;; CALCULATE-CLASS-STAMPS-AND-FLAGS, RESOLVE-BASE-AND-META-CLASSES,
;;; CHECK-SYMBOL-AGAINST-PREVIOUS, ORDER-PACKAGES-BY-USE,
;;; BEST-METHOD-NAME/ENSURE-FUNCTION-METHOD-NAME, and INTERPRET-KIND-TAG (the
;;; static analyzer's own per-class-record interpretation, reused unchanged
;;; by MERGE-ANALYZER-TAG in phase2.lisp).
;;;
;;; This file used to also hold the single global INTERPRET-TAG dispatch that
;;; walked one big flat tag list from every file at once; phase1.lisp (local,
;;; per-file interpretation) and phase2.lisp (the cross-file merge) replaced
;;; that entirely, so it isn't here anymore.  Only the two code paths that
;;; dispatch still exist because INTERPRET-KIND-TAG itself still calls
;;; INTERPRET-TAG recursively, on a KIND record's nested FIXED-FIELD/
;;; VARIABLE-* children -- see MERGE-ANALYZER-TAG for the entry point.

(define-condition bad-cl-defun/defmethod ()
  ((tag :initarg :tag :accessor tag)
   (other-tag :initarg :other-tag :accessor other-tag)
   (gap :initform nil :initarg :gap :accessor gap)
   (slack :initform 0 :initarg :slack :accessor slack)
   (allowed :initform nil :initarg :allowed :accessor allowed))
  (:report (lambda (condition stream)
             (format stream "Error at ~a interpreting tag ~a ~a the tag ~a at ~a is too far away~
                             ~@[ (~d lines apart~@[, ~d of them tag text~]~@[, ~d unaccounted lines allowed~])~]~
                             ~%  Modifier tags must sit directly above the CL_DEFUN/CL_DEFMETHOD ~
                             they describe.  A long CL_DOCSTRING or CL_LAMBDA does NOT count against ~
                             this - a tag's own lines are discounted - so reaching this means real ~
                             code came between them, or a modifier was orphaned by a function that ~
                             moved or was deleted."
                     (tags:source-pos (tag condition))
                     (tags:tag-code (tag condition))
                     (tags:identifier (tag condition))
                     (tags:tag-code (other-tag condition))
                     (tags:source-pos (other-tag condition))
                     (gap condition)
                     (and (plusp (slack condition)) (slack condition))
                     (allowed condition))))
  (:documentation "Error when CL_DEFUN, CL_DEFMETHOD are too far away from their modifiers are too far away"))

(defclass expose-code ()
  ((file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (character-offset% :initarg :character-offset% :accessor character-offset%)
   (namespace% :initform nil :initarg :namespace% :accessor namespace%)
   (lisp-name% :initform nil :initarg :lisp-name% :accessor lisp-name%)
   (best-lisp-name% :initform nil :initarg :best-lisp-name% :accessor best-lisp-name%)
   (lambda-list% :initform nil :initarg :lambda-list% :accessor lambda-list%)
   (declare% :initform nil :initarg :declare% :accessor declare%)
   (docstring% :initform nil :initarg :docstring% :accessor docstring%)
   (docstring-long% :initform nil :initarg :docstring-long% :accessor docstring-long%)
   (unwind-coop% :initarg :unwind-coop% :accessor unwind-coop%)
   (priority% :initform tags::*default-priority* :initarg :priority% :accessor priority%)))

(defclass package-to-create ()
  ((name% :initarg :name% :accessor name%)
   (file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (character-offset% :initarg :character-offset% :accessor character-offset%)
   (packages-to-use% :initarg :packages-to-use% :accessor packages-to-use%)
   (shadow% :initarg :shadow% :accessor shadow%)
   (nicknames% :initarg :nicknames% :accessor nicknames%)))

(defclass function-mixin ()
  ((function-name% :initform nil :initarg :function-name% :accessor function-name%)))

(defclass expose-initializer (expose-code function-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)))

(defclass expose-expose (expose-code function-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)))

(defclass expose-terminator (expose-code function-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)))

(defclass expose-pregcstartup (expose-code function-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)))

(defclass expose-defun (expose-code function-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)
   (provide-declaration% :initform t :initarg :provide-declaration% :accessor provide-declaration%)))

(defclass expose-defun-setf (expose-code function-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)
   (provide-declaration% :initform t :initarg :provide-declaration% :accessor provide-declaration%)))

(defclass expose-extern-defun (expose-code function-mixin)
  ((pointer% :initform nil :initarg :pointer% :accessor pointer%)
   (function-ptr% :initform nil :initarg :function-ptr% :accessor function-ptr%)))

(defclass method-mixin ()
  ((class% :initform nil :initarg :class% :accessor class%)
   (class-name% :initform nil :initarg :class-name% :accessor class-name%)
   (method-name% :initform nil :initarg :method-name% :accessor method-name%)))

(defclass expose-defmethod (expose-code method-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)))

(defclass expose-extern-defmethod (expose-code method-mixin)
  ((pointer% :initform nil :initarg :pointer% :accessor pointer%)))

(defclass class-method-mixin ()
  ((class% :initform nil :initarg :class% :accessor class%)
   (method-name% :initform nil :initarg :method-name% :accessor method-name%)))

(defclass expose-def-class-method (expose-code class-method-mixin)
  ((signature% :initform nil :initarg :signature% :accessor signature%)))

(defclass gc-managed-type ()
  ((file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (c++type% :initarg :c++type% :accessor c++type%)
   (stamp% :initarg :stamp% :accessor stamp%)))

(defclass exposed-class ()
  ((file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (character-offset% :initarg :character-offset% :accessor character-offset%)
   (meta-class% :initarg :meta-class% :accessor meta-class%)
   (docstring% :initarg :docstring% :accessor docstring%)
   (docstring-long% :initarg :docstring-long% :accessor docstring-long%)
   (package% :initarg :package% :accessor package%)
   (class-tag% :initarg :class-tag% :accessor class-tag%)
   (class-key% :initarg :class-key% :accessor class-key%)
   (base% :initarg :base% :accessor base%)
   (lisp-name% :initarg :lisp-name% :accessor lisp-name%)
   (methods% :initform nil :initarg :methods% :accessor methods%)
   (class-methods% :initform nil :initarg :class-methods% :accessor class-methods%)
   (direct-subclasses% :initform nil :accessor direct-subclasses%)
   (stamp% :initform nil :accessor stamp%)
   (flags% :initform nil :accessor flags%)
   ;; Resolved by RESOLVE-BASE-AND-META-CLASSES (called alongside
   ;; CALCULATE-CLASS-STAMPS-AND-FLAGS, once the full CLASSES hash is final):
   ;; BASE-CLASS% is the actual EXPOSED-CLASS object BASE% names, or NIL if
   ;; that C++ base was never itself LISP_CLASS-tagged (a legitimate, silently
   ;; tolerated case -- see CALCULATE-CLASS-STAMPS-AND-FLAGS's own identical
   ;; tolerance for an unresolvable super-class-key).  META-CLASS-OBJECT% is
   ;; the SYNTHETIC-METACLASS META-CLASS% names -- always resolved, never NIL,
   ;; because that lookup errors instead (see LOOKUP-SYNTHETIC-METACLASS).
   (base-class% :initform nil :accessor base-class%)
   (meta-class-object% :initform nil :accessor meta-class-object%)))

(defun is-exposed-class (object)
  (let ((is-exposed (if (typep object 'exposed-class)
                        (slot-boundp object 'class-tag%)
                        nil)))
    is-exposed))


(defmethod print-object ((object exposed-class) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~a" (class-key% object))))

(defclass exposed-internal-class (exposed-class) ())
(defclass exposed-external-class (exposed-class) ())

(defclass expose-symbol ()
  ((lisp-name% :initarg :lisp-name% :accessor lisp-name%)
   (c++-name% :initarg :c++-name% :accessor c++-name%)
   (namespace% :initarg :namespace% :accessor namespace%)
   (package% :initarg :package% :accessor package%)
   (package-str% :initarg :package-str% :accessor package-str%)
   (exported% :initform t :initarg :exported% :accessor exported%)
   (shadow% :initform nil :initarg :shadow% :accessor shadow%)))

(defclass expose-external-symbol (expose-symbol) ())
(defclass expose-shadow-external-symbol (expose-external-symbol) ())
(defclass expose-internal-symbol (expose-symbol) ())
(defclass expose-intern-symbol (expose-symbol) ())

(defclass begin-enum ()
  ((file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (character-offset% :initarg :character-offset% :accessor character-offset%)
   (type% :initarg :type% :accessor type%)
   (symbol% :initarg :symbol% :accessor symbol%)
   (description% :initarg :description% :accessor description%)))

(defclass value-enum ()
  ((file% :initarg :file% :accessor file%)
   (line% :initarg :line% :accessor line%)
   (character-offset% :initarg :character-offset% :accessor character-offset%)
   (symbol% :initarg :symbol% :accessor symbol%)
   (value% :initarg :value% :accessor value%)))

(defclass completed-enum ()
  ((begin-enum% :initarg :begin-enum% :accessor begin-enum%)
   (values% :initarg :values% :accessor values%)))

(defclass kind ()
  ((tag% :initform nil :initarg :tag% :accessor tag%)
   (fixed-fields% :initform nil :accessor fixed-fields%)
   (variable-info% :initform nil :accessor variable-info%)
   (variable-capacity% :initform nil :accessor variable-capacity%)
   (variable-fields% :initform nil :accessor variable-fields%)
   (stamp% :initarg :stamp% :accessor stamp%)
   (flags% :initform nil :accessor flags%)
   (direct-subclasses% :initform nil :accessor direct-subclasses%)))

(defmethod tag% (instance)
  (error "Unable to find TAG% method for ~A.
This probably means you need to run the static analyzer
via `ninja -C build analyze` or `./analyze`." instance))

(defclass exposed-internal-class-kind (kind exposed-internal-class) ())
(defclass exposed-external-class-kind (kind exposed-external-class) ())

(defmethod print-object ((object exposed-internal-class-kind) stream)
  (print-unreadable-object (object stream :type t)
    (when (slot-boundp object 'class-key%)
      (format stream "~a" (class-key% object)))))

(defmethod class-key% ((object kind))
  (tags:stamp-key (tag% object)))
(defmethod base% ((object kind))
  (let ((tag (tag% object)))
    (or (when tag (tags:lisp-class-base tag))
        (tags:parent-class tag))))
(defmethod c++type% ((object kind))
  (class-key% object))
(defmethod tags:stamp-wtag ((object kind))
  (tags:stamp-wtag (tag% object)))

(defun lispify-class-name (tag packages)
  (let ((magic-name (format nil "~a:~a" (gethash (tags:package% tag) packages) (lispify-symbol-name (tags:class-symbol% tag)))))
    (format nil "~s" magic-name)))

(defun maybe-override-name (namespace-tag override-name-tag name packages)
  "* Arguments
- override-name-tag :: A cl-name-tag.
- name :: A string
- packages :: A map of namespace and C++ package names to package name strings.
* Description
If override-name-tag is not nil then return its value, otherwise return name"
  (declare (optimize (debug 3)))
  (if (null override-name-tag)
      name
      (etypecase override-name-tag
        (tags:cl-lispify-name-tag
         (packaged-name namespace-tag override-name-tag packages))
        (tags:cl-name-tag
         (packaged-name namespace-tag override-name-tag packages))
        (tags:cl-pkg-name-tag
         (make-function-method-name
                        :source :maybe-override-name
                        :package (gethash (tags:package% override-name-tag) packages)
                        :name (lispify-symbol-name (tags:name% override-name-tag)))))))

(defun order-packages-by-use (packages)
  "* Arguments
- packages :: A list.
* Description
Sort the packages in order of how they use each other."
  (declare (optimize debug))
  (let ((unsorted (make-hash-table :test #'eq))
        sorted)
    (dolist (p packages)
      (setf (gethash p unsorted) t))
    (loop
       (block restart-top
         (maphash (lambda (p dummy)
                    (declare (ignore dummy))
                    (let ((missing-used nil))
                      (dolist (u (packages-to-use% p))
                        (unless (member u sorted :key (lambda (x) (name% x)) :test #'string=)
                          (setq missing-used t)))
                      (unless missing-used
                        (push p sorted)
                        (remhash p unsorted)
                        (return-from restart-top))))
                  unsorted)
         (if (= (hash-table-count unsorted) 0)
             (return-from order-packages-by-use (nreverse sorted))
             (error "There is a circular use dependency for the packages ~s~%Sorted packages ~s"
                    (let (problem-packages)
                      (maphash (lambda (k v)
                                 (declare (ignore v))
                                 (push (list (name% k) (list :use (packages-to-use% k))) problem-packages))
                               unsorted)
                      problem-packages)
                    (reverse sorted)))))))

(defun check-symbol-against-previous (symbol previous-symbols)
  "* Arguments
- symbol :: A symbol
- previous-symbols :: A hash-table mapping PACKAGE%/LISP-NAME% keys to a
  list of every distinct-by-C++-NAME% symbol already seen for that key.
* Description
Most Lisp-visible names have exactly one C++ identity behind them, so this
list usually has zero or one entries -- but a few have more than one on
purpose: e.g. COMMON-LISP:COMPLEX has both a class's own CXX-NAME=
\"Complex_O\" exposition (from its LISP_CLASS's companion
DETAILED_SYMBOL_EXTERNAL) and a separate, plain SYMBOL_EXTERNAL tag
(src/core/num_co.cc) whose C++-NAME% defaults to \"complex\" since that
tag carries no :CXX-NAME of its own -- each needs its own
_sym_<c++-name> extern declaration downstream (GENERATE-CODE-FOR-SYMBOLS),
so neither may be dropped in favor of the other just because they share a
Lisp-visible name.

SYMBOL is only a genuine duplicate (dropped) when one with the same
C++-NAME% is already in that list -- the common case there being the same
macro tag, living in a shared header, scraped once per translation unit
that #includes it, with no new information in the repeat.  When that
match is found, warn on any mismatch in export/shadow status against it
(a real inconsistency, unlike two distinct C++-NAME%s under one Lisp name,
which is not).

Returns T if SYMBOL should be kept, NIL if it's a genuine repeat (callers
should drop it -- its consistency with the first occurrence has still
been checked above)."
  (let* ((key (format nil "~a/~a" (package% symbol) (lisp-name% symbol)))
         (previous-list (gethash key previous-symbols))
         (same-cxx (find (c++-name% symbol) previous-list :key #'c++-name% :test #'string=)))
    (when same-cxx
      (when (not (eq (exported% symbol) (exported% same-cxx)))
        (warn "The symbol ~a in package ~a was declared twice with different export status - c++-names ~a ~a" (lisp-name% symbol) (package% symbol) (c++-name% symbol) (c++-name% same-cxx)))
      (when (not (eq (shadow% symbol) (shadow% same-cxx)))
        (warn "The symbol ~a in package ~a was declared twice with different shadow status - c++-names ~a ~a" (lisp-name% symbol) (package% symbol) (c++-name% symbol) (c++-name% same-cxx))))
    (if same-cxx
        nil
        (progn
          (push symbol (gethash key previous-symbols))
          t))))

(defun shift-stamp (unshifted-stamp)
  "Stamps are now preshifted two bits and have the object tag #B01 attached to them"
  unshifted-stamp)

;;; ---------------------------------------------------------------------------
;;; Metaclasses.  META-CLASS% on an EXPOSED-CLASS is always a raw C++
;;; expression string (MAYBE-META-CLASS in tags.lisp) -- never a CLASS-KEY%,
;;; because the six metaclass singletons it can name are never themselves
;;; LISP_CLASS-tagged C++ types: they're pre-built core::Instance_O objects
;;; constructed by hand in src/gctools/exposeClasses0.cc's
;;; INITIALIZE_ALLOCATE_METACLASSES, not scraped.  So there is no EXPOSED-CLASS
;;; entry for e.g. "BuiltInClass" to resolve META-CLASS% to, in principle --
;;; a SYNTHETIC-METACLASS placeholder is the only way to give it structure.
;;;
;;; The set is small, fixed, and enumerated directly from that C++ file (the
;;; _lisp->_Roots._The*Class fields and the cl::_sym_*/core::_sym_* symbols
;;; each is built with); all six are listed below even though, as of this
;;; writing, only _TheBuiltInClass (the default) and _TheDerivableCxxClass
;;; (the one LISP_META_CLASS call, on DerivableCxxObject_O) are ever actually
;;; referenced by a real META-CLASS% value.

(defclass synthetic-metaclass ()
  ((cxx-expr% :initarg :cxx-expr% :accessor cxx-expr%)
   (lisp-name% :initarg :lisp-name% :accessor lisp-name%)))

(defmethod print-object ((object synthetic-metaclass) stream)
  (print-unreadable-object (object stream :type t)
    (format stream "~a" (lisp-name% object))))

(defun make-synthetic-metaclass (cxx-expr package-name symbol-name)
  (make-instance 'synthetic-metaclass
   :cxx-expr% cxx-expr
   :lisp-name% (format nil "~s" (format nil "~a:~a" package-name symbol-name))))

(defparameter *synthetic-metaclasses*
  (let ((table (make-hash-table :test #'equal)))
    (dolist (entry (list (make-synthetic-metaclass "_lisp->_Roots._TheClass" "COMMON-LISP" "CLASS")
                         (make-synthetic-metaclass "_lisp->_Roots._TheBuiltInClass" "COMMON-LISP" "BUILT-IN-CLASS")
                         (make-synthetic-metaclass "_lisp->_Roots._TheStandardClass" "COMMON-LISP" "STANDARD-CLASS")
                         (make-synthetic-metaclass "_lisp->_Roots._TheStructureClass" "COMMON-LISP" "STRUCTURE-CLASS")
                         (make-synthetic-metaclass "_lisp->_Roots._TheDerivableCxxClass" "CORE" "DERIVABLE-CXX-CLASS")
                         (make-synthetic-metaclass "_lisp->_Roots._TheClbindCxxClass" "CORE" "CLBIND-CXX-CLASS")))
      (setf (gethash (cxx-expr% entry) table) entry))
    table)
  "Fixed table of all six metaclass singletons INITIALIZE_ALLOCATE_METACLASSES
in src/gctools/exposeClasses0.cc builds, keyed by the canonical (no leading
\"::\") form of the C++ expression that names each one.")

(defun strip-leading-scope (string)
  "Strip a leading \"::\" (C++ absolute-scope qualifier) if present.  The
scraper's own macro-text capture (MAKE-CLASS-KEY, a LISP_META_CLASS(...)
call's argument) preserves this verbatim, but the equivalent value as derived
by the static analyzer (KIND's own BASE% method, from clang's AST -- see
PARENT-CLASS/LISP-CLASS-BASE) never has it: clang has no notion of \"written
with an explicit ::\", it just reports the fully-resolved, namespace-less name
for anything at global scope.  Any code comparing one of these strings against
a known constant (e.g. the RootClass sentinel, or a *SYNTHETIC-METACLASSES*
key) needs both spellings to hit the same comparison, since which one you get
for the very same C++ entity depends on whether that class also has analyzer
KIND data merged in (see CLASS-KEY%/BASE%'s KIND-specialized methods, and the
multiple-inheritance precedence discussion in EXPOSED-INTERNAL-CLASS-KIND) --
it is NOT a reliable signal of anything else about the string."
  (if (and (>= (length string) 2) (string= "::" string :end2 2))
      (subseq string 2)
      string))

(defun lookup-synthetic-metaclass (meta-class-expr)
  "Look META-CLASS-EXPR (a META-CLASS% string, e.g. from MAYBE-META-CLASS) up
in *SYNTHETIC-METACLASSES*, after STRIP-LEADING-SCOPE normalizes away a
leading \"::\" if present.  Errors on anything not in the table -- the set of
real metaclass singletons is small, fixed, and known, so a miss means either a
typo or a new singleton that needs adding above, not something to paper over
with a silent NIL."
  (let ((found (gethash (strip-leading-scope meta-class-expr) *synthetic-metaclasses*)))
    (unless found
      (error "Unknown metaclass expression ~s -- add it to *SYNTHETIC-METACLASSES* in interpret-tags.lisp if this is a real new metaclass singleton" meta-class-expr))
    found))

(define-constant +root-class-sentinel+ "RootClass"
  :test 'string=
  :documentation
  "The one deliberate, documented case of a real, intentionally-untagged C++
base: core::T_O's own base, written ::RootClass (absolute scope) in its
LISP_ABSTRACT_CLASS call in object.h.  RootClass itself is a bare C++
implementation class with no Lisp exposure at all -- T_O (CL's universal T)
is the top of the Lisp class hierarchy, and this is how its LISP_CLASS_TAG
says so explicitly, rather than by omission.  Stored here in its canonical,
no-leading-\"::\" form (see STRIP-LEADING-SCOPE) -- compare against that, not
against BASE% directly.")

(defun resolve-base-and-meta-classes (classes)
  "For every EXPOSED-CLASS in CLASSES, resolve META-CLASS-OBJECT% to the
SYNTHETIC-METACLASS META-CLASS% names (never NIL -- LOOKUP-SYNTHETIC-METACLASS
errors instead), and BASE-CLASS% to the actual EXPOSED-CLASS object BASE%
names -- NIL only when BASE% is NIL or is the explicit +ROOT-CLASS-SENTINEL+;
any other unresolvable BASE% is an error, not a silent NIL.  (Unlike that,
CALCULATE-CLASS-STAMPS-AND-FLAGS's own super-class-key lookup stays tolerant
of a miss -- it only needs to know whether to treat the class as a traversal
root, and an erroring BASE-CLASS% lookup already ran first, in MERGE-UNITS,
to catch real problems before stamp assignment ever sees them.)

An unresolvable, non-sentinel BASE% almost always means the base class *is*
tagged, just not under the key this scraper's naive namespace-prefixing
derived -- e.g. a class written as plain \"General_O\" from within a
namespace that reaches core::General_O only via a `using namespace core;`,
not by writing core::General_O explicitly.  The fix is normally to qualify
the base name in the C++ source, not to relax this check."
  (maphash (lambda (key class)
             (declare (ignore key))
             ;; CLASSES also holds plain KIND records -- C++ classes the
             ;; static analyzer found and computed GC layout for, but which
             ;; were never LISP_CLASS/LISP_EXTERNAL_CLASS-tagged (so never
             ;; CHANGE-CLASSed into an EXPOSED-*-CLASS-KIND in MERGE-CLASS).
             ;; Those have no Lisp-side base or metaclass concept at all --
             ;; skip them here, same as everywhere else that distinguishes
             ;; "actually exposed" from "analyzer-only" via TYPEP EXPOSED-CLASS.
             (when (typep class 'exposed-class)
               (let ((base-key (base% class)))
                 (setf (base-class% class)
                       (cond
                         ((null base-key) nil)
                         ((string= (strip-leading-scope base-key) +root-class-sentinel+) nil)
                         (t (let ((candidate (gethash base-key classes)))
                              (or (and (typep candidate 'exposed-class) candidate)
                                  (error "Class ~a's base ~s was not found among the LISP_CLASS/LISP_EXTERNAL_CLASS-tagged classes.~@
Either give it an explicit ~s base like core::T_O does, if it's genuinely meant to have no Lisp-side parent, or qualify ~
the base name with its namespace in the C++ source (e.g. core::General_O instead of General_O) if it relies on ~
`using namespace ...;` for C++ to find it -- this scraper's namespace-prefixing can't see through that."
                                         (class-key% class) base-key +root-class-sentinel+)))))))
               (setf (meta-class-object% class)
                     (lookup-synthetic-metaclass (meta-class% class)))))
           classes))

(defun calculate-class-stamps-and-flags (classes gc-managed-types)
  (declare (optimize (debug 3)))
  (let ((cur-unshifted-stamp 0) ; start at 1
        top-classes)
    (labels ((traverse-assign-stamps (class flags)
               (declare (optimize (debug 3)))
               (setf (stamp% class) (shift-stamp (incf cur-unshifted-stamp)))
               (cond
                 ((string= "core::WrappedPointer_O" (class-key% class))
                  (setf flags :FLAGS_STAMP_IN_WRAPPER))
                 ((or (string= "core::Instance_O" (class-key% class))
                      (string= "core::FuncallableInstance_O" (class-key% class)))
                  (setf flags :FLAGS_STAMP_IN_RACK))
                 ((string= "core::DerivableCxxObject_O" (class-key% class))
                  (setf flags :FLAGS_STAMP_IN_CALLBACK)))
               (setf (flags% class) flags)
               (dolist (subclass (direct-subclasses% class))
                 (traverse-assign-stamps subclass flags))))
      (maphash (lambda (key class)
                 (declare (ignore key))
                 (let ((super-class-key (base% class)))
                   (if super-class-key
                       (let ((super-class (gethash (base% class) classes)))
                         (if super-class
                             (progn
                               (push class (direct-subclasses% super-class)))
                             (push class top-classes)))
                       (push class top-classes))))
               classes)
      (dolist (top-class top-classes)
        (traverse-assign-stamps top-class :FLAGS_STAMP_IN_HEADER)))
    (maphash (lambda (key type)
               (declare (ignore key))
               (setf (stamp% type) (shift-stamp (incf cur-unshifted-stamp))))
             gc-managed-types)))

(defun ensure-function-method-name (obj)
  (unless (typep obj 'function-method-name)
    (error "~s must be a function-method-name" obj))
  obj)

(defun best-method-name (class-name lisp-method-name)
    ;;(format t "best-method-name class-name ~s  lisp-method-name: ~s~%" class-name lisp-method-name)
  (unless (string= (subseq class-name (- (length class-name) 2)) "_O")
    (error "Bad class name for method - it must end in _O instead: ~s" class-name))
  (let ((copy (function-method-name-copy lisp-method-name)))
    (setf (class% copy) (lispify-symbol-name (subseq class-name 0 (- (length class-name) 2))))
    copy))

;;; ---------------------------------------------------------------------------
;;; INTERPRET-KIND-TAG is the static analyzer's own per-class-record
;;; interpretation: reused unchanged (via MERGE-ANALYZER-TAG in phase2.lisp)
;;; for folding a CLASS-KIND/TEMPLATED-KIND/CONTAINER-KIND/BITUNIT-CONTAINER-
;;; KIND record into the CLASSES/GC-MANAGED-TYPES hash.  It recurses into a
;;; kind-tag's nested FIXED-FIELD/VARIABLE-* children via INTERPRET-TAG, so
;;; that generic and those six methods are the only pieces of the old global
;;; per-tag dispatch still here -- everything else that used to dispatch on
;;; INTERPRET-TAG (functions, methods, classes, symbols, enums, package
;;; registration, modifier-tag latching...) is now local, per-file work done
;;; directly in phase1.lisp, with no generic-function dispatch involved.

(defstruct (tag-interpreter-state (:conc-name "STATE-"))
  (cur-kind nil))

(defgeneric interpret-tag (tag state))

(defun interpret-kind-tag (tag state table)
  (let ((kind (make-instance 'kind :tag% tag))
        (key (tags:stamp-key tag)))
    (unless (gethash key table)
      (setf (gethash key table) kind))
    (setf (state-cur-kind state) kind)
    ;; Inner records (fixed-field, variable-*) are now nested in the
    ;; kind-tag's :contains slot rather than appearing as sibling
    ;; top-level tags.  Dispatch them here so the existing per-class
    ;; interpret-tag methods (which read state-cur-kind) keep working.
    (dolist (child (tags:contains tag))
      (interpret-tag child state))
    (setf (state-cur-kind state) nil)))

(defmethod interpret-tag ((tag tags:fixed-field) state)
  (let ((kind (state-cur-kind state)))
    (assert (not (null kind)))
    (assert (null (variable-info% kind)))
    (setf (fixed-fields% kind) (nconc (fixed-fields% kind) (list tag)))))

(defmethod interpret-tag ((tag tags:variable-bit-array0) state)
  (let ((kind (state-cur-kind state)))
    (assert (not (null kind)))
    (assert (null (variable-info% kind)))
    (setf (variable-info% kind) tag)))
(defmethod interpret-tag ((tag tags:variable-array0) state)
  (let ((kind (state-cur-kind state)))
    (assert (not (null kind)))
    (assert (null (variable-info% kind)))
    (setf (variable-info% kind) tag)))
(defmethod interpret-tag ((tag tags:variable-capacity) state)
  (let ((kind (state-cur-kind state)))
    (assert (not (null kind)))
    (assert (not (null (variable-info% kind))))
    (assert (null (variable-capacity% kind)))
    (setf (variable-capacity% kind) tag)))
(defmethod interpret-tag ((tag tags:variable-field) state)
  (let ((kind (state-cur-kind state)))
    (assert (not (null kind)))
    (assert (not (null (variable-info% kind))))
    (assert (not (null (variable-capacity% kind))))
    (assert (listp (variable-fields% kind)))
    (setf (variable-fields% kind) (nconc (variable-fields% kind) (list tag)))))
(defmethod interpret-tag ((tag tags:variable-field-only) state)
  (let ((kind (state-cur-kind state)))
    (assert (not (null kind)))
    (assert (not (null (variable-info% kind))))
    (assert (not (null (variable-capacity% kind))))
    (assert (null (variable-fields% kind)))
    (setf (variable-fields% kind) tag)))
