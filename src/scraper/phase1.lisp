(in-package :cscrape)

;;; ---------------------------------------------------------------------------
;;; Phase 1: interpret one file's flat tag list into a FILE-UNIT.
;;;
;;; Tags form a simple imperative language interpreted by this state machine.
;;; For example CL_LISPIFY_NAME gets a name ready, and then CL_DEFUN (or w/e)
;;; reads a name from the state if there is one.
;;; Phase 1 interprets one preprocessed translation unit into a FILE-UNIT;
;;; the FILE-UNITs from Clasp's translation units are then combined in phase 2.
;;; Some declarations require information across translation units. For these
;;; we make "pending" objects. See pending.lisp for more details.

(defstruct (p1-state (:conc-name "P1-"))
  (cur-lambda nil)
  (cur-priority nil)
  (cur-name nil)
  (cur-docstring nil)
  (cur-docstring-long nil)
  (cur-unwind-coop nil)
  (cur-declare nil)
  (cur-package-nickname-tags nil)
  (cur-package-use-tags nil)
  (cur-package-shadow-tags nil)
  (cur-namespace-tag nil)
  (cur-class nil)
  (cur-meta-class nil)
  (cur-begin-enum nil)
  (cur-values nil)
  ;; local (per-file) dedup of gc-managed-type-tag by C++ type string; phase 2
  ;; dedups again across files the same way.
  (gc-managed-types (make-hash-table :test #'equal))
  ;; local namespace/package-id -> package-str map, built from this file's own
  ;; NAMESPACE_PACKAGE_ASSOCIATION_TAGs as they're seen.
  (packages (make-hash-table :test #'equal))
  (functions nil) (methods nil) (class-methods nil) (classes nil) (symbols nil) (enums nil)
  (pregcstartups nil) (initializers nil) (exposes nil) (terminators nil)
  (forwards nil) (package-to-creates nil) (package-associations nil)
  (defconstant-ints nil) (defparameters nil) (enum-vars nil))

(defgeneric interpret-tag1 (tag state))

(defun reset-function-latches (state)
  (setf (p1-cur-lambda state) nil
        (p1-cur-declare state) nil
        (p1-cur-docstring state) nil
        (p1-cur-docstring-long state) nil
        (p1-cur-unwind-coop state) nil
        (p1-cur-priority state) nil
        (p1-cur-name state) nil))

(defmethod interpret-tag1 ((tag tags:namespace-tag) state)
  (setf (p1-cur-namespace-tag state) tag))
(defmethod interpret-tag1 ((tag tags:cl-name-tag) state)
  (setf (p1-cur-name state) tag))
(defmethod interpret-tag1 ((tag tags:cl-lispify-name-tag) state)
  (setf (p1-cur-name state) tag))
(defmethod interpret-tag1 ((tag tags:cl-pkg-name-tag) state)
  (setf (p1-cur-name state) tag))
(defmethod interpret-tag1 ((tag tags:meta-class-tag) state)
  (setf (p1-cur-meta-class state) tag))
(defmethod interpret-tag1 ((tag tags:cl-lambda-tag) state)
  (setf (p1-cur-lambda state) tag))
(defmethod interpret-tag1 ((tag tags:cl-declare-tag) state)
  (setf (p1-cur-declare state) tag))
(defmethod interpret-tag1 ((tag tags:cl-docstring-tag) state)
  (setf (p1-cur-docstring state) tag))
(defmethod interpret-tag1 ((tag tags:cl-docstring-long-tag) state)
  (setf (p1-cur-docstring-long state) tag))
(defmethod interpret-tag1 ((tag tags:cl-unwind-coop-tag) state)
  (setf (p1-cur-unwind-coop state) tag))
(defmethod interpret-tag1 ((tag tags:cl-priority-tag) state)
  (setf (p1-cur-priority state) tag))
(defmethod interpret-tag1 ((tag tags:package-nickname-tag) state)
  (push tag (p1-cur-package-nickname-tags state)))
(defmethod interpret-tag1 ((tag tags:package-use-tag) state)
  (push tag (p1-cur-package-use-tags state)))
(defmethod interpret-tag1 ((tag tags:package-shadow-tag) state)
  (push tag (p1-cur-package-shadow-tags state)))

(defmethod interpret-tag1 ((tag tags:forwards-tag) state)
  (push tag (p1-forwards state)))

;;; package registration -- locally buildable in full; the
;;; namespace<->package association fact itself is also kept raw, for phase 2
;;; to fold into the global tables.

(defmethod interpret-tag1 ((tag tags:namespace-package-association-tag) state)
  (push tag (p1-package-associations state))
  (setf (gethash (tags:namespace% tag) (p1-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package% tag) (p1-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package-str% tag) (p1-packages state)) (tags:package-str% tag))
  (push (make-instance 'package-to-create
         :file% (tags:file% tag)
         :line% (tags:line% tag)
         :character-offset% (tags:character-offset% tag)
         :name% (tags:package-str% tag)
         :packages-to-use% (mapcar #'tags:name% (p1-cur-package-use-tags state))
         :shadow% (mapcar #'tags:name% (p1-cur-package-shadow-tags state))
         :nicknames% (mapcar #'tags:name% (p1-cur-package-nickname-tags state)))
        (p1-package-to-creates state))
  (setf (p1-cur-package-use-tags state) nil
        (p1-cur-package-shadow-tags state) nil
        (p1-cur-package-nickname-tags state) nil))

;;; CL_DEFCONSTANT_INT -- fully local, same namespace->package lookup as
;;; NAMESPACE_PACKAGE_ASSOCIATION's own per-file table (the composed INTERN_
;;; call emits its own separate SYMBOL_INTERN tag, handled entirely by the
;;; existing symbol machinery; this tag only needs to say "this namespace+
;;; name has this integer value", so the symbol's own package resolution
;;; doesn't need redoing here).
;;;
;;; If the value isn't a parseable integer literal, e.g. because the
;;; C++ argument is an enum constant rather than a true preprocessor macro,
;;; fall back to treating this as a CL_DEFPARAMETER
;;; instead of erroring: the real value still gets set correctly at C++
;;; runtime (via ->defconstant(expression)), it just can't be a
;;; compile-time Lisp DEFCONSTANT.
;;; Possible TODO - in that case we should maybe somehow let Lisp know that
;;; the variable is a constant in the sense of not being rebindable, even
;;; if we can't tell it its value.

(defmethod interpret-tag1 ((tag tags:cl-defconstant-int-tag) state)
  (let* ((namespace (tags:namespace% tag))
         (package-str (or (gethash namespace (p1-packages state))
                           (error "CL_DEFCONSTANT_INT ~s: no NAMESPACE_PACKAGE_ASSOCIATION for namespace ~s in this file"
                                  tag namespace)))
         (value (parse-cxx-integer (tags:value% tag))))
    (if value
        (push (make-instance 'expose-defconstant-int
               :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
               :namespace% namespace :package-str% package-str
               :lisp-name% (tags:symbol% tag)
               :value% value)
              (p1-defconstant-ints state))
        (push (make-instance 'expose-defparameter
               :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
               :namespace% namespace :package-str% package-str
               :lisp-name% (tags:symbol% tag))
              (p1-defparameters state)))))

;;; CL_DEFPARAMETER -- same shape as CL_DEFCONSTANT_INT, minus the value:
;;; the scraper never sees (or needs) the C++ expression at all, since the
;;; generated Lisp side is just a bare DEFVAR.

(defmethod interpret-tag1 ((tag tags:cl-defparameter-tag) state)
  (let* ((namespace (tags:namespace% tag))
         (package-str (or (gethash namespace (p1-packages state))
                           (error "CL_DEFPARAMETER ~s: no NAMESPACE_PACKAGE_ASSOCIATION for namespace ~s in this file"
                                  tag namespace))))
    (push (make-instance 'expose-defparameter
           :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
           :namespace% namespace :package-str% package-str
           :lisp-name% (tags:symbol% tag))
          (p1-defparameters state))))

;;; functions / extern functions

(defmethod interpret-tag1 ((tag tags:cl-defun-tag) state)
  (error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state) (p1-cur-priority state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (packaged-function-name
           (maybe-override-name
            namespace-tag (p1-cur-name state)
            (packaged-name namespace-tag tag (p1-packages state))
            (p1-packages state)))
         (namespace (tags:namespace% namespace-tag))
         (signature-text (tags:signature-text% tag))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                          (parse-lambda-list-from-signature signature-text)))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state)))
         (unwind-coop (tags:maybe-unwind-coop (p1-cur-unwind-coop state)))
         (priority (tags:maybe-priority (p1-cur-priority state))))
    (multiple-value-bind (function-name full-function-name simple-function)
        (extract-function-name-from-signature signature-text tag)
      (declare (ignore function-name))
      (warn-unqualified-signature-types signature-text namespace tag)
      (push (make-instance 'expose-defun
             :namespace% namespace
             :lisp-name% (ensure-function-method-name packaged-function-name)
             :function-name% full-function-name
             :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
             :lambda-list% lambda-list :declare% declare-form
             :docstring% docstring :docstring-long% docstring-long
             :unwind-coop% unwind-coop :priority% priority
             :provide-declaration% simple-function :signature% signature-text)
            (p1-functions state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-defun-setf-tag) state)
  (error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state) (p1-cur-priority state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (packaged-function-name
           (maybe-override-name
            namespace-tag (p1-cur-name state)
            (packaged-name namespace-tag tag (p1-packages state))
            (p1-packages state)))
         (namespace (tags:namespace% namespace-tag))
         (signature-text (tags:signature-text% tag))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                          (parse-lambda-list-from-signature signature-text)))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state)))
         (unwind-coop (tags:maybe-unwind-coop (p1-cur-unwind-coop state)))
         (priority (tags:maybe-priority (p1-cur-priority state))))
    (multiple-value-bind (function-name full-function-name simple-function)
        (extract-function-name-from-signature signature-text tag)
      (declare (ignore function-name))
      (warn-unqualified-signature-types signature-text namespace tag)
      (push (make-instance 'expose-defun-setf
             :namespace% namespace
             :lisp-name% (ensure-function-method-name packaged-function-name)
             :function-name% full-function-name
             :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
             :lambda-list% lambda-list :declare% declare-form
             :docstring% docstring :docstring-long% docstring-long
             :unwind-coop% unwind-coop :priority% priority
             :provide-declaration% simple-function :signature% signature-text)
            (p1-functions state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-extern-defun-tag) state)
  (error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (packaged-function-name
           (maybe-override-name
            namespace-tag (p1-cur-name state)
            (packaged-name namespace-tag tag (p1-packages state))
            (p1-packages state)))
         (pointer (string-trim " " (tags:pointer% tag)))
         (function-name (extract-function-name-from-pointer pointer tag))
         (function-ptr (esrap:parse 'function-ptr pointer))
         (namespace (function-ptr-namespace function-ptr))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                          (and (function-ptr-type function-ptr)
                               (convert-function-ptr-to-lambda-list function-ptr))))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state))))
    (push (make-instance 'expose-extern-defun
           :namespace% namespace
           :lisp-name% (ensure-function-method-name packaged-function-name)
           :function-name% function-name
           :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
           :lambda-list% lambda-list :declare% declare-form
           :docstring% docstring :docstring-long% docstring-long
           :pointer% pointer :function-ptr% function-ptr)
          (p1-functions state)))
  (reset-function-latches state))

;;; methods -- fully resolved locally except for the :CLASS% slot, which must
;;; point at the single canonical (analyzer-merged, cross-file-deduped) class
;;; object phase 2 builds; see pending.lisp.  Captured as (CLASS-KEY . object).

(defmethod interpret-tag1 ((tag tags:cl-defmethod-tag) state)
  (error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (multiple-value-bind (tag-class-name method-name)
      (extract-method-name-from-signature (tags:signature-text% tag))
    (let* ((namespace-tag (p1-cur-namespace-tag state))
           (class-name (or tag-class-name (tags:name% (p1-cur-class state))))
           (class-key (make-class-key namespace-tag class-name))
           (packaged-method-name
             (maybe-override-name
              namespace-tag (p1-cur-name state)
              (packaged-name namespace-tag method-name (p1-packages state))
              (p1-packages state)))
           (best-lisp-name (best-method-name class-name packaged-method-name))
           (signature-text (tags:signature-text% tag))
           (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                            (parse-lambda-list-from-signature signature-text :class t)))
           (declare-form (tags:maybe-declare (p1-cur-declare state)))
           (docstring (tags:maybe-docstring (p1-cur-docstring state)))
           (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state))))
      (push (list class-key
                  (make-instance 'expose-defmethod
                   :class-name% class-name
                   :lisp-name% (ensure-function-method-name packaged-method-name)
                   :best-lisp-name% (ensure-function-method-name best-lisp-name)
                   :method-name% method-name
                   :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
                   :lambda-list% lambda-list :declare% declare-form
                   :docstring% docstring :docstring-long% docstring-long))
            (p1-methods state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-def-class-method-tag) state)
  (error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (multiple-value-bind (tag-class-name method-name)
      (extract-class-method-name-from-signature (tags:signature-text% tag))
    (let* ((namespace-tag (p1-cur-namespace-tag state))
           (class-name (or tag-class-name (tags:name% (p1-cur-class state))))
           (class-key (make-class-key namespace-tag class-name))
           (packaged-method-name
             (maybe-override-name
              namespace-tag (p1-cur-name state)
              (packaged-name namespace-tag method-name (p1-packages state))
              (p1-packages state)))
           (signature-text (tags:signature-text% tag))
           (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                            (parse-lambda-list-from-signature signature-text)))
           (declare-form (tags:maybe-declare (p1-cur-declare state)))
           (docstring (tags:maybe-docstring (p1-cur-docstring state)))
           (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state))))
      (push (list class-key
                  (make-instance 'expose-def-class-method
                   :lisp-name% (ensure-function-method-name packaged-method-name)
                   :method-name% method-name
                   :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
                   :lambda-list% lambda-list :declare% declare-form
                   :docstring% docstring :docstring-long% docstring-long))
            (p1-class-methods state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-extern-defmethod-tag) state)
  (error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (method-name (extract-method-name-from-pointer (tags:pointer% tag) tag))
         (class-name (tags:class-name% tag))
         (class-key (make-class-key namespace-tag class-name))
         (packaged-method-name
           (maybe-override-name
            namespace-tag (p1-cur-name state)
            (packaged-name namespace-tag method-name (p1-packages state))
            (p1-packages state)))
         (best-lisp-name (best-method-name class-name packaged-method-name))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state)) ""))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state)))
         (pointer (tags:pointer% tag)))
    (push (list class-key
                (make-instance 'expose-extern-defmethod
                 :class-name% class-name
                 :lisp-name% (ensure-function-method-name packaged-method-name)
                 :best-lisp-name% (ensure-function-method-name best-lisp-name)
                 :method-name% method-name
                 :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
                 :lambda-list% lambda-list :declare% declare-form
                 :docstring% docstring :docstring-long% docstring-long :pointer% pointer))
          (p1-methods state)))
  (reset-function-latches state))

;;; classes -- deferred (need the global package table, and global merge with
;;; this class's data from any other file, and with the static analyzer's
;;; layout "kind" data for this class)

(defmethod interpret-tag1 ((tag tags:lisp-internal-class-tag) state)
  (when (p1-cur-docstring state)
    (error-if-bad-expose-info-setup* tag (p1-cur-docstring state)))
  (when (p1-cur-docstring-long state)
    (error-if-bad-expose-info-setup* tag (p1-cur-docstring-long state)))
  (unless (p1-cur-namespace-tag state) (error 'missing-namespace :tag tag))
  (unless (string= (tags:namespace% (p1-cur-namespace-tag state)) (tags:namespace% tag))
    (error 'namespace-mismatch :tag tag))
  (setf (p1-cur-class state) tag)
  (push (make-instance 'pending-class
         :primary-tag tag :namespace-tag (p1-cur-namespace-tag state)
         :meta-class-tag (p1-cur-meta-class state) :docstring-tag (p1-cur-docstring state)
         :docstring-long-tag (p1-cur-docstring-long state))
        (p1-classes state))
  (setf (p1-cur-docstring state) nil (p1-cur-docstring-long state) nil
        (p1-cur-priority state) nil (p1-cur-meta-class state) nil))

(defmethod interpret-tag1 ((tag tags:lisp-external-class-tag) state)
  (when (p1-cur-docstring state)
    (error-if-bad-expose-info-setup* tag (p1-cur-docstring state)))
  (when (p1-cur-docstring-long state)
    (error-if-bad-expose-info-setup* tag (p1-cur-docstring-long state)))
  (unless (p1-cur-namespace-tag state) (error 'missing-namespace :tag tag))
  (unless (string= (tags:namespace% (p1-cur-namespace-tag state)) (tags:namespace% tag))
    (error 'namespace-mismatch :tag tag))
  (setf (p1-cur-class state) tag)
  (push (make-instance 'pending-class
         :primary-tag tag :namespace-tag (p1-cur-namespace-tag state)
         :meta-class-tag (p1-cur-meta-class state) :docstring-tag (p1-cur-docstring state)
         :docstring-long-tag (p1-cur-docstring-long state))
        (p1-classes state))
  (setf (p1-cur-docstring state) nil (p1-cur-docstring-long state) nil
        (p1-cur-priority state) nil (p1-cur-meta-class state) nil))

;;; gc-managed-type -- fully local; only the cross-file first-wins dedup is deferred

(defmethod interpret-tag1 ((tag tags:gc-managed-type-tag) state)
  (let ((type-key (tags:c++type% tag)))
    (unless (gethash type-key (p1-gc-managed-types state))
      (setf (gethash type-key (p1-gc-managed-types state))
            (make-instance 'gc-managed-type
             :file% (tags:file% tag) :line% (tags:line% tag) :c++type% type-key)))))

;;; enums -- fully local; no packaged-name resolution is ever done for the
;;; enum TYPE itself. CL_BEGIN_ENUM's SYMBOL is always an already-interned
;;; symbol's backing C++ variable, by the usual _sym_<name> convention, so it
;;; implies a Lisp special variable the same way CL_DEFPARAMETER's symbol
;;; does -- see BEGIN-ENUM-VAR-NAMESPACE-AND-NAME (format.lisp). Resolving
;;; the namespace to a package needs the global table, so this is deferred
;;; to phase 2 (PENDING-ENUM-VAR), just like PENDING-SYMBOL.

(defmethod interpret-tag1 ((tag tags:cl-begin-enum-tag) state)
  (when (p1-cur-begin-enum state)
    (error 'tag-error
           :message "Unexpected CL_BEGIN_ENUM - previous CL_BEGIN_ENUM at ~a:~d"
           :message-args (list (file% (p1-cur-begin-enum state))
                                (line% (p1-cur-begin-enum state)))
           :tag tag))
  (setf (p1-cur-begin-enum state)
        (make-instance 'begin-enum
         :file% (tags:file% tag) :line% (tags:line% tag)
         :character-offset% (tags:character-offset% tag)
         :type% (maybe-namespace-type (p1-cur-namespace-tag state) (tags:type% tag))
         :symbol% (maybe-namespace-symbol (p1-cur-namespace-tag state) (tags:symbol% tag))
         :description% (tags:description% tag))
        (p1-cur-values state) nil)
  (multiple-value-bind (namespace name)
      (begin-enum-var-namespace-and-name (p1-cur-namespace-tag state) (tags:symbol% tag))
    (push (make-instance 'pending-enum-var
           :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
           :namespace% namespace :lisp-name% name)
          (p1-enum-vars state))))

(defmethod interpret-tag1 ((tag tags:cl-value-enum-tag) state)
  (push (make-instance 'value-enum
         :file% (tags:file% tag) :line% (tags:line% tag)
         :character-offset% (tags:character-offset% tag)
         :symbol% (maybe-namespace-symbol (p1-cur-namespace-tag state) (tags:symbol% tag))
         :value% (maybe-namespace-enum (p1-cur-namespace-tag state) (tags:value% tag)))
        (p1-cur-values state)))

(defmethod interpret-tag1 ((tag tags:cl-end-enum-tag) state)
  (let ((end-symbol (maybe-namespace-symbol (p1-cur-namespace-tag state) (tags:symbol% tag))))
    (unless (p1-cur-begin-enum state) (error 'tag-error :message "Missing BEGIN_ENUM" :tag tag))
    (unless (p1-cur-values state) (error 'tag-error :message "Missing VALUES" :tag tag))
    (unless (string= (symbol% (p1-cur-begin-enum state)) end-symbol)
      (error 'tag-error
             :message "Mismatch between symbols of CL_BEGIN_ENUM ~a and CL_END_ENUM ~a"
             :message-args (list (maybe-namespace-symbol
                                   (p1-cur-namespace-tag state) (symbol% (p1-cur-begin-enum state)))
                                  (maybe-namespace-symbol (p1-cur-namespace-tag state) end-symbol))
             :tag tag))
    (push (make-instance 'completed-enum
           :begin-enum% (p1-cur-begin-enum state) :values% (p1-cur-values state))
          (p1-enums state))
    (setf (p1-cur-begin-enum state) nil (p1-cur-values state) nil)))

;;; symbols -- deferred in full (needs the global namespace<->package tables)

(defmethod interpret-tag1 ((tag tags:symbol-tag) state)
  (push (make-instance 'pending-symbol :primary-tag tag) (p1-symbols state)))

;;; pregcstartup / initializer / expose / terminator -- fully local, no
;;; packaged-name resolution is ever done for these either

(defmacro define-local-function-tag1 (tag-class make-class accessor)
  `(defmethod interpret-tag1 ((tag ,tag-class) state)
     (let* ((namespace (tags:namespace% (p1-cur-namespace-tag state)))
            (signature-text (tags:signature-text% tag)))
       (multiple-value-bind (function-name full-function-name)
           (extract-function-name-from-signature signature-text tag)
         (declare (ignore function-name))
         (push (make-instance ',make-class
                :namespace% namespace :function-name% full-function-name
                :file% (tags:file% tag) :line% (tags:line% tag)
                :character-offset% (tags:character-offset% tag))
               (,accessor state))))))

(define-local-function-tag1 tags:cl-initializer-tag expose-initializer p1-initializers)
(define-local-function-tag1 tags:cl-expose-tag expose-expose p1-exposes)
(define-local-function-tag1 tags:cl-terminator-tag expose-terminator p1-terminators)
(define-local-function-tag1 tags:cl-pregcstartup-tag expose-pregcstartup p1-pregcstartups)

(defun interpret-file-tags (tags source-pathname)
  "Interpret TAGS (the already-character-offset-annotated flat tag list for one
source file) into a FILE-UNIT."
  (let ((state (make-p1-state)))
    (dolist (tag tags)
      (interpret-tag1 tag state))
    (make-instance 'file-unit
     :source-pathname source-pathname
     :functions (nreverse (p1-functions state))
     :methods (nreverse (p1-methods state))
     :class-methods (nreverse (p1-class-methods state))
     :classes (nreverse (p1-classes state))
     :symbols (nreverse (p1-symbols state))
     :enums (nreverse (p1-enums state))
     :gc-managed-types (loop for v being the hash-values of (p1-gc-managed-types state) collect v)
     :pregcstartups (nreverse (p1-pregcstartups state))
     :initializers (nreverse (p1-initializers state))
     :exposes (nreverse (p1-exposes state))
     :terminators (nreverse (p1-terminators state))
     :forwards (nreverse (p1-forwards state))
     :package-to-creates (nreverse (p1-package-to-creates state))
     :package-associations (nreverse (p1-package-associations state))
     :defconstant-ints (nreverse (p1-defconstant-ints state))
     :defparameters (nreverse (p1-defparameters state))
     :enum-vars (nreverse (p1-enum-vars state)))))
