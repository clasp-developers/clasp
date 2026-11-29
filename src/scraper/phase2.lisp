(in-package :cscrape)

;;; ---------------------------------------------------------------------------
;;; Phase 2: merge every file's FILE-UNIT (plus, optionally, the separate
;;; static analyzer's raw GC-layout tag stream) into the 14-value
;;; declarative shape consumed by code-generator.lisp. See MERGE-UNITS'
;;; own docstring below for what each of the 14 is.
;;;
;;; Functions and methods arrive from phase 1 already fully resolved (real
;;; CSCRAPE objects, names and lambda-lists and all -- see pending.lisp); the
;;; only two things phase 2 still has to do for them are (a) dedup-merge
;;; functions across files (an inline method/function defined in a header is
;;; re-seen, identically, by every file that #includes it) and (b) look a
;;; method's owning class up by key and attach it, once that class exists.
;;;
;;; Order of operations matters, but only in the ways that are inherent to
;;; the data, not as an accident of input-list order:
;;;   1. namespace<->package tables, from every unit's package associations --
;;;      PACKAGES-TO-CREATE ordering (step 6) needs these; name resolution
;;;      itself no longer does, it already happened in phase 1.
;;;   2. the analyzer's GC layout ("kind") data, folded in BEFORE any class
;;;      tag -- this makes the LISP_CLASS_TAG <-> analyzer-kind merge always
;;;      take the "upgrade a kind via CHANGE-CLASS" path, regardless of which
;;;      file happened to come first in the input list.
;;;   3. classes, so...
;;;   4. ...methods can look their owning class up and attach.
;;;   5. functions/symbols dedup-merge.
;;;   6. everything else is an order-independent dedup-merge.
;;;   7. final global passes over the now-complete CLASSES hash: stamps/flags/
;;;      DIRECT-SUBCLASSES%, then BASE-CLASS%/META-CLASS-OBJECT% resolution
;;;      (RESOLVE-BASE-AND-META-CLASSES in interpret-tags.lisp) -- this is the
;;;      thing the original scraper never gave you: BASE% and META-CLASS%
;;;      were always just C++-name strings, with no way to get at the actual
;;;      Lisp-side class object or name they referred to.

(defstruct (p2-state (:conc-name "P2-"))
  (namespace-to-assoc (make-hash-table :test #'equal))
  (package-to-assoc (make-hash-table :test #'equal))
  (packages (make-hash-table :test #'equal))
  (packages-to-create nil)
  (classes (make-hash-table :test #'equal))
  (gc-managed-types (make-hash-table :test #'equal))
  (functions nil) (setf-functions nil) (symbols nil)
  (enums nil) (pregcstartups nil) (initializers nil) (exposes nil) (terminators nil)
  (forwards nil) (defconstant-ints nil) (defparameters nil)
  (previous-symbols (make-hash-table :test #'equal)))

(defun merge-package-association (tag state)
  (setf (gethash (tags:namespace% tag) (p2-namespace-to-assoc state)) tag)
  (setf (gethash (tags:package% tag) (p2-package-to-assoc state)) tag)
  (setf (gethash (tags:namespace% tag) (p2-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package% tag) (p2-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package-str% tag) (p2-packages state)) (tags:package-str% tag)))

(defun merge-package-to-create (ptc state)
  (pushnew ptc (p2-packages-to-create state)
           :test #'string= :key #'name%))

(defun merge-analyzer-tag (tag state)
  "Fold one top-level tag from the static analyzer's raw .sif into the global
classes/gc-managed-types hashes."
  (etypecase tag
    (tags:forwards-tag (push tag (p2-forwards state)))
    ((or tags:class-kind tags:templated-kind)
     (setf (gethash (tags:stamp-key tag) (p2-classes state))
           (interpret-kind-tag tag)))
    ((or tags:container-kind tags:bitunit-container-kind)
     (setf (gethash (tags:stamp-key tag) (p2-gc-managed-types state))
           (interpret-kind-tag tag)))))

(defun merge-class (pc state)
  (let* ((tag (pc-primary-tag pc))
         (namespace-tag (pc-namespace-tag pc))
         (class-key (make-class-key namespace-tag (tags:name% tag)))
         (existing (gethash class-key (p2-classes state)))
         (meta-class (tags:maybe-meta-class namespace-tag (pc-meta-class-tag pc)))
         (docstring (tags:maybe-docstring (pc-docstring-tag pc)))
         (docstring-long (tags:maybe-docstring-long (pc-docstring-long-tag pc)))
         (base (make-class-key namespace-tag (tags:base% tag)))
         (lisp-name (lispify-class-name tag (p2-packages state)))
         (external (typep tag 'tags:lisp-external-class-tag)))
    (if existing
        (when (typep existing 'kind)
          (change-class existing (if external 'exposed-external-class-kind
                                      'exposed-internal-class-kind)
                        :file% (tags:file% tag) :line% (tags:line% tag)
                        :package% (tags:package% tag) :character-offset% (tags:character-offset% tag)
                        :meta-class% meta-class :docstring% docstring :docstring-long% docstring-long
                        :base% base :class-key% class-key :lisp-name% lisp-name :class-tag% tag))
        (setf (gethash class-key (p2-classes state))
              (make-instance (if external 'exposed-external-class 'exposed-internal-class)
                             :file% (tags:file% tag) :line% (tags:line% tag)
                             :package% (tags:package% tag) :character-offset% (tags:character-offset% tag)
                             :meta-class% meta-class :docstring% docstring :docstring-long% docstring-long
                             :base% base :class-key% class-key :lisp-name% lisp-name :class-tag% tag)))))

(defun merge-method-into (class-key obj getter setter state)
  "Look CLASS-KEY up in the already-merged classes table, attach OBJ's :CLASS%
to it, and dedup-merge OBJ onto the class's methods list. GETTER/SETTER are the
class's METHODS%/CLASS-METHODS% accessor and its SETF function."
  (let ((class (gethash class-key (p2-classes state))))
    (unless class (error "Couldn't find class ~a for method ~a" class-key obj))
    (setf (class% obj) class)
    (let* ((key (function-method-name-key (lisp-name% obj)))
           (existing (funcall getter class)))
      (unless (find key existing :test #'string=
                    :key (lambda (o) (function-method-name-key (lisp-name% o))))
        (funcall setter (cons obj existing) class)))))

(defun merge-function-into (obj state)
  "Dedup-merge an already fully-resolved function/setf-function object into
the right global list, the same pushnew-by-lisp-name way as methods."
  (flet ((key (o) (function-method-name-key (lisp-name% o))))
    (if (typep obj 'expose-defun-setf)
        (pushnew obj (p2-setf-functions state) :test #'string= :key #'key)
        (pushnew obj (p2-functions state) :test #'string= :key #'key))))

(defun merge-symbol (ps state)
  (let* ((tag (ps-primary-tag ps))
         (c++-name (or (tags:c++-name% tag) (tags:lisp-name% tag)))
         (namespace (or (tags:namespace% tag)
                        (tags:namespace%
                         (let ((nst (gethash (tags:package% tag) (p2-package-to-assoc state))))
                           (unless nst
                             (error "Couldn't find package-to-assoc for tag: ~s - did you use a wrong package name like KwPkg?????" tag))
                           nst))))
         (package (or (tags:package% tag)
                      (tags:package% (gethash (tags:namespace% tag) (p2-namespace-to-assoc state)))))
         (lisp-name (tags:lisp-name% tag))
         (exported (typep tag 'tags:symbol-external-tag))
         (shadow (typep tag 'tags:symbol-shadow-external-tag))
         (symbol (make-instance 'expose-symbol
                  :lisp-name% lisp-name :c++-name% c++-name :namespace% namespace :package% package
                  :package-str% (gethash package (p2-packages state))
                  :exported% exported :shadow% shadow)))
    (when (check-symbol-against-previous symbol (p2-previous-symbols state))
      (push symbol (p2-symbols state)))))

(defun merge-units (units &optional analyzer-tags)
  "UNITS is a list of FILE-UNIT objects (one per scraped source file).
ANALYZER-TAGS, if given, is the flat raw tag list read from the separate
static analyzer's combined .sif (TAGS:FORWARDS-TAG / TAGS:CLASS-KIND / ... --
unchanged legacy format, read with CSCRAPE:READ-SIF-FILE).  Returns 14
values describing the primitive Clasp:

1. PACKAGES-TO-CREATE -- list of PACKAGE-TO-CREATE objects, one per
   NAMESPACE_PACKAGE_ASSOCIATION-registered package (NAME%/PACKAGES-TO-USE%/
   NICKNAMES%/SHADOW%, the latter three from any preceding PACKAGE_USE/
   PACKAGE_NICKNAME/PACKAGE_SHADOW tags), topologically sorted by :USE
   dependency (ORDER-PACKAGES-BY-USE) so a package using another always
   comes later.
2. FUNCTIONS -- list of EXPOSE-DEFUN/EXPOSE-EXTERN-DEFUN objects (plain
   CL_DEFUN/CL_EXTERN_DEFUN-tagged free functions), deduped by lisp-name
   across files.
3. SETF-FUNCTIONS -- same, but EXPOSE-DEFUN-SETF/EXPOSE-EXTERN-DEFUN-SETF
   objects (CL_DEFUN_SETF-tagged, registered as (SETF NAME)).
4. SYMBOLS -- list of EXPOSE-SYMBOL objects: explicit symbol declarations
   from SYMBOL_SC_/SYMBOL_EXPORT_SC_/SYMBOL_EXPORT/SYMBOL_SHADOW_EXPORT_SC_/
   DETAILED_SYMBOL_EXPORT_SC_/INTERN_ tags (including the one every
   LISP_CLASS/LISP_EXTERNAL_CLASS/LISP_ABSTRACT_CLASS emits for its own
   class symbol) -- NOT functions/methods, which are auto-exported by a
   wholly separate runtime mechanism never requiring one of these tags at
   all (see CODE-GENERATOR.LISP's COLLECT-AUTO-EXPORTED-FUNCTIONS).  Deduped
   by CHECK-SYMBOL-AGAINST-PREVIOUS: true repeats of the same C++ identity
   are dropped, but distinct C++ identities that happen to share a
   Lisp-visible name (e.g. COMMON-LISP:COMPLEX) are both kept -- see the
   \"Two phases\" section of README.md.
5. CLASSES -- hash table, class-key -> class object: either an
   EXPOSED-INTERNAL-CLASS/EXPOSED-EXTERNAL-CLASS (from a
   LISP_CLASS/LISP_ABSTRACT_CLASS/LISP_EXTERNAL_CLASS tag; redeclarations
   across files already folded together by MERGE-CLASS) or a bare,
   analyzer-only KIND (a C++ type the static analyzer knows the GC layout
   of but no macro tag ever exposed to Lisp).  By the time MERGE-UNITS
   returns, every class has also had its STAMP%/DIRECT-SUBCLASSES%
   (step 7's CALCULATE-CLASS-STAMPS-AND-FLAGS) and BASE-CLASS%/
   META-CLASS-OBJECT% (RESOLVE-BASE-AND-META-CLASSES) filled in.
6. GC-MANAGED-TYPES -- hash table, C++ type string -> KIND object, for
   GC-managed types that are never classes at all: the analyzer's
   CONTAINER-KIND/BITUNIT-CONTAINER-KIND records (e.g. the GCVector/GCArray
   storage backing Lisp vectors) plus any explicit GC_MANAGED_TYPE tags.
7. ENUMS -- list of enum groups, one per CL_BEGIN_ENUM/CL_VALUE_ENUM*/
   CL_END_ENUM tag run, deduped by the begin-tag's symbol.
8. PREGCSTARTUPS -- CL_PRE_GC_STARTUP-tagged function records (run before
   the GC is up).
9. INITIALIZERS -- CL_INITIALIZER-tagged function records (run during
   normal bootstrap initialization).
10. EXPOSES -- CL_EXPOSE-tagged function records (run during the
    expose-classes-and-methods pass).
11. TERMINATORS -- CL_TERMINATOR-tagged function records (run at
    shutdown).
12. FORWARDS -- the static analyzer's own FORWARDS-TAG list (forward-
    declared/incomplete C++ types it saw but couldn't fully analyze),
    passed through unmerged -- ANALYZER-TAGS is the only source for this
    one; UNITS never contributes to it.
13. DEFCONSTANT-INTS -- list of EXPOSE-DEFCONSTANT-INT objects, one per
    CL_DEFCONSTANT_INT tag whose value parsed (NAMESPACE%/PACKAGE-STR%/
    LISP-NAME%/VALUE%, the last already parsed to a real integer by
    PARSE-CXX-INTEGER) -- deduped by package+lisp-name the same way SYMBOLS
    is.  The symbol itself is declared/exported by the SYMBOL_INTERN tag
    CL_DEFCONSTANT_INT composes in alongside this one (hence already
    present in SYMBOLS, above); this entry only carries the integer value
    that symbol is a DEFCONSTANT of.  A CL_DEFCONSTANT_INT whose value
    DIDN'T parse (e.g. an enum constant rather than a true macro) is
    reclassified as a DEFPARAMETER back in phase 1 instead -- see
    PARSE-CXX-INTEGER's docstring.
14. DEFPARAMETERS -- list of EXPOSE-DEFPARAMETER objects, from three
    sources, all producing the same shape (NAMESPACE%/PACKAGE-STR%/
    LISP-NAME%, deduped by package+lisp-name the same way SYMBOLS is):
    CL_DEFPARAMETER tags and unparseable-value CL_DEFCONSTANT_INT tags
    (both share SYMBOLS' composed-INTERN_ relationship, like
    DEFCONSTANT-INTS above), plus CL_BEGIN_ENUM's implied variable (its
    SYMBOL argument, an _sym_<name>-convention reference to an
    already-declared/exported symbol -- resolved from a PENDING-ENUM-VAR via
    the namespace<->package tables from step 1, since CL_BEGIN_ENUM carries
    no explicit package argument of its own).  Generates a bare DEFVAR.

8 through 11 are each collected into one of the four generated
pre_gc_startup_inc.h/initializers_inc.h/expose_inc.h/terminators_inc.h
files; see \"What it generates\" in README.md."
  (let ((state (make-p2-state)))
    ;; 1. namespace<->package tables and package registration
    (dolist (unit units)
      (dolist (tag (unit-package-associations unit)) (merge-package-association tag state))
      (dolist (ptc (unit-package-to-creates unit)) (merge-package-to-create ptc state)))
    ;; 2. analyzer GC layout data, before any class tag (see docstring above)
    (dolist (tag analyzer-tags) (merge-analyzer-tag tag state))
    ;; 3. classes
    (dolist (unit units)
      (dolist (pc (unit-classes unit)) (merge-class pc state)))
    ;; 4. methods (classes must already be registered) -- already fully
    ;; resolved by phase 1; just look the class up by key and attach.
    (dolist (unit units)
      (dolist (entry (unit-methods unit))
        (merge-method-into (first entry) (second entry)
                            #'methods% #'(setf methods%) state))
      (dolist (entry (unit-class-methods unit))
        (merge-method-into (first entry) (second entry)
                            #'class-methods% #'(setf class-methods%) state)))
    ;; 5. functions and symbols
    (dolist (unit units)
      (dolist (f (unit-functions unit)) (merge-function-into f state))
      (dolist (ps (unit-symbols unit)) (merge-symbol ps state)))
    ;; 6. everything else: order-independent dedup-merges
    (dolist (unit units)
      (dolist (e (unit-enums unit))
        (pushnew e (p2-enums state) :test #'string= :key (lambda (x) (symbol% (begin-enum% x)))))
      (dolist (gmt (unit-gc-managed-types unit))
        (unless (gethash (c++type% gmt) (p2-gc-managed-types state))
          (setf (gethash (c++type% gmt) (p2-gc-managed-types state)) gmt)))
      (dolist (x (unit-pregcstartups unit))
        (pushnew x (p2-pregcstartups state) :test #'string= :key #'function-name%))
      (dolist (x (unit-initializers unit))
        (pushnew x (p2-initializers state) :test #'string= :key #'function-name%))
      (dolist (x (unit-exposes unit))
        (pushnew x (p2-exposes state) :test #'string= :key #'function-name%))
      (dolist (x (unit-terminators unit))
        (pushnew x (p2-terminators state) :test #'string= :key #'function-name%))
      (dolist (x (unit-forwards unit)) (push x (p2-forwards state)))
      (dolist (x (unit-defconstant-ints unit))
        (pushnew x (p2-defconstant-ints state) :test #'string=
                 :key (lambda (o) (format nil "~a/~a" (package-str% o) (lisp-name% o)))))
      (dolist (x (unit-defparameters unit))
        (pushnew x (p2-defparameters state) :test #'string=
                 :key (lambda (o) (format nil "~a/~a" (package-str% o) (lisp-name% o)))))
      (dolist (x (unit-enum-vars unit))
        (let ((package-str (or (gethash (namespace% x) (p2-packages state))
                                (error "CL_BEGIN_ENUM ~a: no NAMESPACE_PACKAGE_ASSOCIATION for namespace ~s anywhere in the build"
                                       (lisp-name% x) (namespace% x)))))
          (pushnew (make-instance 'expose-defparameter
                    :file% (file% x) :line% (line% x) :character-offset% (character-offset% x)
                    :namespace% (namespace% x) :package-str% package-str
                    :lisp-name% (lisp-name% x))
                   (p2-defparameters state) :test #'string=
                   :key (lambda (o) (format nil "~a/~a" (package-str% o) (lisp-name% o)))))))
    ;; 7. final global passes, reused unchanged from interpret-tags.lisp
    (calculate-class-stamps-and-flags (p2-classes state) (p2-gc-managed-types state))
    (resolve-base-and-meta-classes (p2-classes state))
    (values (order-packages-by-use (p2-packages-to-create state))
            (p2-functions state)
            (p2-setf-functions state)
            (p2-symbols state)
            (p2-classes state)
            (p2-gc-managed-types state)
            (p2-enums state)
            (p2-pregcstartups state)
            (p2-initializers state)
            (p2-exposes state)
            (p2-terminators state)
            (p2-forwards state)
            (p2-defconstant-ints state)
            (p2-defparameters state))))
