(in-package :scraper2)

;;; ---------------------------------------------------------------------------
;;; Phase 2: merge every file's FILE-UNIT (plus, optionally, the separate
;;; static analyzer's raw GC-layout tag stream) into the same 11-value
;;; declarative shape src/scraper/interpret-tags.lisp's INTERPRET-TAG used to
;;; produce, so code-generator.lisp can consume it completely unchanged.
;;;
;;; Functions and methods arrive from phase 1 already fully resolved (real
;;; CSCRAPE objects, names and lambda-lists and all -- see pending.lisp); the
;;; only two things phase 2 still has to do for them are (a) dedup-merge
;;; functions across files the same way the original scraper did (an inline
;;; method/function defined in a header is re-seen, identically, by every
;;; file that #includes it) and (b) look a method's owning class up by key
;;; and attach it, once that class exists.
;;;
;;; Order of operations matters, but only in the ways that are inherent to
;;; the data, not as an accident of input-list order:
;;;   1. namespace<->package tables, from every unit's package associations --
;;;      PACKAGES-TO-CREATE ordering (step 6) needs these; name resolution
;;;      itself no longer does, it already happened in phase 1.
;;;   2. the analyzer's GC layout ("kind") data, folded in BEFORE any class
;;;      tag -- this makes the LISP_CLASS_TAG <-> analyzer-kind merge always
;;;      take the "upgrade a kind via CHANGE-CLASS" path, regardless of which
;;;      file happened to come first in the input list.  (In the original
;;;      single-pass interpreter, whichever of the two arrived first in the
;;;      global concatenated tag stream won the hash slot, and a kind arriving
;;;      *after* its class had already been exposed was silently dropped --
;;;      see the design discussion upthread.  Doing the analyzer pass first,
;;;      unconditionally, removes that ordering dependency entirely.)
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
  (forwards nil)
  (previous-symbols (make-hash-table :test #'equal)))

(defun merge-package-association (tag state)
  (setf (gethash (tags:namespace% tag) (p2-namespace-to-assoc state)) tag)
  (setf (gethash (tags:package% tag) (p2-package-to-assoc state)) tag)
  (setf (gethash (tags:namespace% tag) (p2-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package% tag) (p2-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package-str% tag) (p2-packages state)) (tags:package-str% tag)))

(defun merge-package-to-create (ptc state)
  (pushnew ptc (p2-packages-to-create state)
           :test #'string= :key #'cscrape::name%))

(defun merge-analyzer-tag (tag state)
  "Fold one top-level tag from the static analyzer's raw .sif into the global
classes/gc-managed-types hashes, via the exact same per-tag logic as
src/scraper/interpret-tags.lisp (reused unchanged)."
  (etypecase tag
    (tags:forwards-tag (push tag (p2-forwards state)))
    ((or tags:class-kind tags:templated-kind)
     (cscrape::interpret-kind-tag tag (cscrape::make-tag-interpreter-state) (p2-classes state)))
    ((or tags:container-kind tags:bitunit-container-kind)
     (cscrape::interpret-kind-tag tag (cscrape::make-tag-interpreter-state) (p2-gc-managed-types state)))))

(defun merge-class (pc state)
  (let* ((tag (pc-primary-tag pc))
         (namespace-tag (pc-namespace-tag pc))
         (class-key (cscrape::make-class-key namespace-tag (tags:name% tag)))
         (existing (gethash class-key (p2-classes state)))
         (meta-class (tags:maybe-meta-class namespace-tag (pc-meta-class-tag pc)))
         (docstring (tags:maybe-docstring (pc-docstring-tag pc)))
         (docstring-long (tags:maybe-docstring-long (pc-docstring-long-tag pc)))
         (base (cscrape::make-class-key namespace-tag (tags:base% tag)))
         (lisp-name (cscrape::lispify-class-name tag (p2-packages state)))
         (external (typep tag 'tags:lisp-external-class-tag)))
    (if existing
        (when (typep existing 'cscrape::kind)
          (change-class existing (if external 'cscrape::exposed-external-class-kind
                                      'cscrape::exposed-internal-class-kind)
                        :file% (tags:file% tag) :line% (tags:line% tag)
                        :package% (tags:package% tag) :character-offset% (tags:character-offset% tag)
                        :meta-class% meta-class :docstring% docstring :docstring-long% docstring-long
                        :base% base :class-key% class-key :lisp-name% lisp-name :class-tag% tag))
        (setf (gethash class-key (p2-classes state))
              (make-instance (if external 'cscrape::exposed-external-class 'cscrape::exposed-internal-class)
                             :file% (tags:file% tag) :line% (tags:line% tag)
                             :package% (tags:package% tag) :character-offset% (tags:character-offset% tag)
                             :meta-class% meta-class :docstring% docstring :docstring-long% docstring-long
                             :base% base :class-key% class-key :lisp-name% lisp-name :class-tag% tag)))))

(defun merge-method-into (class-key obj getter setter state)
  "Look CLASS-KEY up in the already-merged classes table, attach OBJ's :CLASS%
to it, and dedup-merge OBJ onto the class's methods list the same way the
original scraper's single global pass did -- an inline method is re-seen,
identically, by every file that #includes its class, so this must be a
pushnew by lisp-name, not a plain push.  GETTER/SETTER are the class's
METHODS%/CLASS-METHODS% accessor and its SETF function."
  (let ((class (gethash class-key (p2-classes state))))
    (unless class (error "Couldn't find class ~a for method ~a" class-key obj))
    (setf (cscrape::class% obj) class)
    (let* ((key (cscrape::function-method-name-key (cscrape::lisp-name% obj)))
           (existing (funcall getter class)))
      (unless (find key existing :test #'string=
                    :key (lambda (o) (cscrape::function-method-name-key (cscrape::lisp-name% o))))
        (funcall setter (cons obj existing) class)))))

(defun merge-function-into (obj state)
  "Dedup-merge an already fully-resolved function/setf-function object into
the right global list, the same pushnew-by-lisp-name way as methods."
  (flet ((key (o) (cscrape::function-method-name-key (cscrape::lisp-name% o))))
    (if (typep obj 'cscrape::expose-defun-setf)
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
         (symbol (make-instance 'cscrape::expose-symbol
                  :lisp-name% lisp-name :c++-name% c++-name :namespace% namespace :package% package
                  :package-str% (gethash package (p2-packages state))
                  :exported% exported :shadow% shadow)))
    (cscrape::check-symbol-against-previous symbol (p2-previous-symbols state))
    (push symbol (p2-symbols state))))

(defun merge-units (units &optional analyzer-tags)
  "UNITS is a list of FILE-UNIT objects (one per scraped source file).
ANALYZER-TAGS, if given, is the flat raw tag list read from the separate
static analyzer's combined .sif (TAGS:FORWARDS-TAG / TAGS:CLASS-KIND / ... --
unchanged legacy format, read with CSCRAPE:READ-SIF-FILE).  Returns the same
11 values src/scraper/interpret-tags.lisp's INTERPRET-TAG used to return."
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
                            #'cscrape::methods% #'(setf cscrape::methods%) state))
      (dolist (entry (unit-class-methods unit))
        (merge-method-into (first entry) (second entry)
                            #'cscrape::class-methods% #'(setf cscrape::class-methods%) state)))
    ;; 5. functions and symbols
    (dolist (unit units)
      (dolist (f (unit-functions unit)) (merge-function-into f state))
      (dolist (ps (unit-symbols unit)) (merge-symbol ps state)))
    ;; 6. everything else: order-independent dedup-merges
    (dolist (unit units)
      (dolist (e (unit-enums unit))
        (pushnew e (p2-enums state) :test #'string= :key (lambda (x) (cscrape::symbol% (cscrape::begin-enum% x)))))
      (dolist (gmt (unit-gc-managed-types unit))
        (unless (gethash (cscrape::c++type% gmt) (p2-gc-managed-types state))
          (setf (gethash (cscrape::c++type% gmt) (p2-gc-managed-types state)) gmt)))
      (dolist (x (unit-pregcstartups unit))
        (pushnew x (p2-pregcstartups state) :test #'string= :key #'cscrape::function-name%))
      (dolist (x (unit-initializers unit))
        (pushnew x (p2-initializers state) :test #'string= :key #'cscrape::function-name%))
      (dolist (x (unit-exposes unit))
        (pushnew x (p2-exposes state) :test #'string= :key #'cscrape::function-name%))
      (dolist (x (unit-terminators unit))
        (pushnew x (p2-terminators state) :test #'string= :key #'cscrape::function-name%))
      (dolist (x (unit-forwards unit)) (push x (p2-forwards state))))
    ;; 7. final global passes, reused unchanged from interpret-tags.lisp
    (cscrape::calculate-class-stamps-and-flags (p2-classes state) (p2-gc-managed-types state))
    (cscrape::resolve-base-and-meta-classes (p2-classes state))
    (values (cscrape::order-packages-by-use (p2-packages-to-create state))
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
            (p2-forwards state))))
