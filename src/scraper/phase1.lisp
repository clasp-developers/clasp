(in-package :scraper2)

;;; ---------------------------------------------------------------------------
;;; Phase 1: interpret one file's flat tag list into a FILE-UNIT.
;;;
;;; This is structurally the same state machine as
;;; src/scraper/interpret-tags.lisp's INTERPRET-TAG dispatch -- a single
;;; sequential walk tracking "what namespace/class are we textually inside,
;;; what modifier tags are latched directly above the next real tag" -- just
;;; scoped to one file, and stopping short of anything that needs the global
;;; namespace->package table or the global class table (see pending.lisp).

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
  ;; NAMESPACE_PACKAGE_ASSOCIATION_TAGs as they're seen -- see pending.lisp's
  ;; discussion of why this is safe to resolve locally.
  (packages (make-hash-table :test #'equal))
  (functions nil) (methods nil) (class-methods nil) (classes nil) (symbols nil) (enums nil)
  (pregcstartups nil) (initializers nil) (exposes nil) (terminators nil)
  (forwards nil) (package-to-creates nil) (package-associations nil))

(defgeneric interpret-tag1 (tag state))

(defun reset-function-latches (state)
  (setf (p1-cur-lambda state) nil
        (p1-cur-declare state) nil
        (p1-cur-docstring state) nil
        (p1-cur-docstring-long state) nil
        (p1-cur-unwind-coop state) nil
        (p1-cur-priority state) nil
        (p1-cur-name state) nil))

;;; context / modifier latches -- identical in spirit to interpret-tags.lisp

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

;;; package registration -- locally buildable in full (see pending.lisp); the
;;; namespace<->package association fact itself is also kept raw, for phase 2
;;; to fold into the global tables.

(defmethod interpret-tag1 ((tag tags:namespace-package-association-tag) state)
  (push tag (p1-package-associations state))
  (setf (gethash (tags:namespace% tag) (p1-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package% tag) (p1-packages state)) (tags:package-str% tag))
  (setf (gethash (tags:package-str% tag) (p1-packages state)) (tags:package-str% tag))
  (push (make-instance 'cscrape::package-to-create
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

;;; functions / extern functions -- fully resolved locally; see pending.lisp.

(defmethod interpret-tag1 ((tag tags:cl-defun-tag) state)
  (cscrape::error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state) (p1-cur-priority state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (packaged-function-name
           (cscrape::maybe-override-name
            namespace-tag (p1-cur-name state)
            (cscrape::packaged-name namespace-tag tag (p1-packages state))
            (p1-packages state)))
         (namespace (tags:namespace% namespace-tag))
         (signature-text (tags:signature-text% tag))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                          (cscrape::parse-lambda-list-from-signature signature-text)))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state)))
         (unwind-coop (tags:maybe-unwind-coop (p1-cur-unwind-coop state)))
         (priority (tags:maybe-priority (p1-cur-priority state))))
    (multiple-value-bind (function-name full-function-name simple-function)
        (cscrape::extract-function-name-from-signature signature-text tag)
      (declare (ignore function-name))
      (cscrape::warn-unqualified-signature-types signature-text namespace tag)
      (push (make-instance 'cscrape::expose-defun
             :namespace% namespace
             :lisp-name% (cscrape::ensure-function-method-name packaged-function-name)
             :function-name% full-function-name
             :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
             :lambda-list% lambda-list :declare% declare-form
             :docstring% docstring :docstring-long% docstring-long
             :unwind-coop% unwind-coop :priority% priority
             :provide-declaration% simple-function :signature% signature-text)
            (p1-functions state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-defun-setf-tag) state)
  (cscrape::error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state) (p1-cur-priority state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (packaged-function-name
           (cscrape::maybe-override-name
            namespace-tag (p1-cur-name state)
            (cscrape::packaged-name namespace-tag tag (p1-packages state))
            (p1-packages state)))
         (namespace (tags:namespace% namespace-tag))
         (signature-text (tags:signature-text% tag))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                          (cscrape::parse-lambda-list-from-signature signature-text)))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state)))
         (unwind-coop (tags:maybe-unwind-coop (p1-cur-unwind-coop state)))
         (priority (tags:maybe-priority (p1-cur-priority state))))
    (multiple-value-bind (function-name full-function-name simple-function)
        (cscrape::extract-function-name-from-signature signature-text tag)
      (declare (ignore function-name))
      (cscrape::warn-unqualified-signature-types signature-text namespace tag)
      (push (make-instance 'cscrape::expose-defun-setf
             :namespace% namespace
             :lisp-name% (cscrape::ensure-function-method-name packaged-function-name)
             :function-name% full-function-name
             :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
             :lambda-list% lambda-list :declare% declare-form
             :docstring% docstring :docstring-long% docstring-long
             :unwind-coop% unwind-coop :priority% priority
             :provide-declaration% simple-function :signature% signature-text)
            (p1-functions state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-extern-defun-tag) state)
  (cscrape::error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (packaged-function-name
           (cscrape::maybe-override-name
            namespace-tag (p1-cur-name state)
            (cscrape::packaged-name namespace-tag tag (p1-packages state))
            (p1-packages state)))
         (pointer (string-trim " " (tags:pointer% tag)))
         (function-name (cscrape::extract-function-name-from-pointer pointer tag))
         (function-ptr (esrap:parse 'cscrape::function-ptr pointer))
         (namespace (cscrape::function-ptr-namespace function-ptr))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                          (and (cscrape::function-ptr-type function-ptr)
                               (cscrape::convert-function-ptr-to-lambda-list function-ptr))))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state))))
    (push (make-instance 'cscrape::expose-extern-defun
           :namespace% namespace
           :lisp-name% (cscrape::ensure-function-method-name packaged-function-name)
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
  (cscrape::error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (multiple-value-bind (tag-class-name method-name)
      (cscrape::extract-method-name-from-signature (tags:signature-text% tag))
    (let* ((namespace-tag (p1-cur-namespace-tag state))
           (class-name (or tag-class-name (tags:name% (p1-cur-class state))))
           (class-key (cscrape::make-class-key namespace-tag class-name))
           (packaged-method-name
             (cscrape::maybe-override-name
              namespace-tag (p1-cur-name state)
              (cscrape::packaged-name namespace-tag method-name (p1-packages state))
              (p1-packages state)))
           (best-lisp-name (cscrape::best-method-name class-name packaged-method-name))
           (signature-text (tags:signature-text% tag))
           (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                            (cscrape::parse-lambda-list-from-signature signature-text :class t)))
           (declare-form (tags:maybe-declare (p1-cur-declare state)))
           (docstring (tags:maybe-docstring (p1-cur-docstring state)))
           (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state))))
      (push (list class-key
                  (make-instance 'cscrape::expose-defmethod
                   :class-name% class-name
                   :lisp-name% (cscrape::ensure-function-method-name packaged-method-name)
                   :best-lisp-name% (cscrape::ensure-function-method-name best-lisp-name)
                   :method-name% method-name
                   :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
                   :lambda-list% lambda-list :declare% declare-form
                   :docstring% docstring :docstring-long% docstring-long))
            (p1-methods state))))
  (reset-function-latches state))

;; NB: TAGS:CLASP-DEFMETHOD-TAG has no handler in extract-tags.lisp's
;; *tag-handlers* (its DEFINE-TAG-HANDLER call is #+(or)'d out in tags.lisp),
;; so it is never actually produced by the scanner; no INTERPRET-TAG1 method
;; is needed for it here, matching the original interpret-tags.lisp's only
;; nominal (but dead) support for it.

(defmethod interpret-tag1 ((tag tags:cl-def-class-method-tag) state)
  (cscrape::error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (multiple-value-bind (tag-class-name method-name)
      (cscrape::extract-class-method-name-from-signature (tags:signature-text% tag))
    (let* ((namespace-tag (p1-cur-namespace-tag state))
           (class-name (or tag-class-name (tags:name% (p1-cur-class state))))
           (class-key (cscrape::make-class-key namespace-tag class-name))
           (packaged-method-name
             (cscrape::maybe-override-name
              namespace-tag (p1-cur-name state)
              (cscrape::packaged-name namespace-tag method-name (p1-packages state))
              (p1-packages state)))
           (signature-text (tags:signature-text% tag))
           (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state))
                            (cscrape::parse-lambda-list-from-signature signature-text)))
           (declare-form (tags:maybe-declare (p1-cur-declare state)))
           (docstring (tags:maybe-docstring (p1-cur-docstring state)))
           (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state))))
      (push (list class-key
                  (make-instance 'cscrape::expose-def-class-method
                   :lisp-name% (cscrape::ensure-function-method-name packaged-method-name)
                   :method-name% method-name
                   :file% (tags:file% tag) :line% (tags:line% tag) :character-offset% (tags:character-offset% tag)
                   :lambda-list% lambda-list :declare% declare-form
                   :docstring% docstring :docstring-long% docstring-long))
            (p1-class-methods state))))
  (reset-function-latches state))

(defmethod interpret-tag1 ((tag tags:cl-extern-defmethod-tag) state)
  (cscrape::error-if-bad-expose-info-setup
   tag (p1-cur-name state) (p1-cur-lambda state) (p1-cur-declare state)
   (p1-cur-docstring state) (p1-cur-docstring-long state))
  (let* ((namespace-tag (p1-cur-namespace-tag state))
         (method-name (cscrape::extract-method-name-from-pointer (tags:pointer% tag) tag))
         (class-name (tags:class-name% tag))
         (class-key (cscrape::make-class-key namespace-tag class-name))
         (packaged-method-name
           (cscrape::maybe-override-name
            namespace-tag (p1-cur-name state)
            (cscrape::packaged-name namespace-tag method-name (p1-packages state))
            (p1-packages state)))
         (best-lisp-name (cscrape::best-method-name class-name packaged-method-name))
         (lambda-list (or (tags:maybe-lambda-list (p1-cur-lambda state)) ""))
         (declare-form (tags:maybe-declare (p1-cur-declare state)))
         (docstring (tags:maybe-docstring (p1-cur-docstring state)))
         (docstring-long (tags:maybe-docstring-long (p1-cur-docstring-long state)))
         (pointer (tags:pointer% tag)))
    (push (list class-key
                (make-instance 'cscrape::expose-extern-defmethod
                 :class-name% class-name
                 :lisp-name% (cscrape::ensure-function-method-name packaged-method-name)
                 :best-lisp-name% (cscrape::ensure-function-method-name best-lisp-name)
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
    (cscrape::error-if-bad-expose-info-setup* tag (p1-cur-docstring state)))
  (when (p1-cur-docstring-long state)
    (cscrape::error-if-bad-expose-info-setup* tag (p1-cur-docstring-long state)))
  (unless (p1-cur-namespace-tag state) (error 'cscrape::missing-namespace :tag tag))
  (unless (string= (tags:namespace% (p1-cur-namespace-tag state)) (tags:namespace% tag))
    (error 'cscrape::namespace-mismatch :tag tag))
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
    (cscrape::error-if-bad-expose-info-setup* tag (p1-cur-docstring state)))
  (when (p1-cur-docstring-long state)
    (cscrape::error-if-bad-expose-info-setup* tag (p1-cur-docstring-long state)))
  (unless (p1-cur-namespace-tag state) (error 'cscrape::missing-namespace :tag tag))
  (unless (string= (tags:namespace% (p1-cur-namespace-tag state)) (tags:namespace% tag))
    (error 'cscrape::namespace-mismatch :tag tag))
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
            (make-instance 'cscrape::gc-managed-type
             :file% (tags:file% tag) :line% (tags:line% tag) :c++type% type-key)))))

;;; enums -- fully local; no packaged-name resolution is ever done for enums

(defmethod interpret-tag1 ((tag tags:cl-begin-enum-tag) state)
  (when (p1-cur-begin-enum state)
    (error 'cscrape::tag-error
           :message "Unexpected CL_BEGIN_ENUM - previous CL_BEGIN_ENUM at ~a:~d"
           :message-args (list (cscrape::file% (p1-cur-begin-enum state))
                                (cscrape::line% (p1-cur-begin-enum state)))
           :tag tag))
  (setf (p1-cur-begin-enum state)
        (make-instance 'cscrape::begin-enum
         :file% (tags:file% tag) :line% (tags:line% tag)
         :character-offset% (tags:character-offset% tag)
         :type% (cscrape::maybe-namespace-type (p1-cur-namespace-tag state) (tags:type% tag))
         :symbol% (cscrape::maybe-namespace-symbol (p1-cur-namespace-tag state) (tags:symbol% tag))
         :description% (tags:description% tag))
        (p1-cur-values state) nil))

(defmethod interpret-tag1 ((tag tags:cl-value-enum-tag) state)
  (push (make-instance 'cscrape::value-enum
         :file% (tags:file% tag) :line% (tags:line% tag)
         :character-offset% (tags:character-offset% tag)
         :symbol% (cscrape::maybe-namespace-symbol (p1-cur-namespace-tag state) (tags:symbol% tag))
         :value% (cscrape::maybe-namespace-enum (p1-cur-namespace-tag state) (tags:value% tag)))
        (p1-cur-values state)))

(defmethod interpret-tag1 ((tag tags:cl-end-enum-tag) state)
  (let ((end-symbol (cscrape::maybe-namespace-symbol (p1-cur-namespace-tag state) (tags:symbol% tag))))
    (unless (p1-cur-begin-enum state) (error 'cscrape::tag-error :message "Missing BEGIN_ENUM" :tag tag))
    (unless (p1-cur-values state) (error 'cscrape::tag-error :message "Missing VALUES" :tag tag))
    (unless (string= (cscrape::symbol% (p1-cur-begin-enum state)) end-symbol)
      (error 'cscrape::tag-error
             :message "Mismatch between symbols of CL_BEGIN_ENUM ~a and CL_END_ENUM ~a"
             :message-args (list (cscrape::maybe-namespace-symbol
                                   (p1-cur-namespace-tag state) (cscrape::symbol% (p1-cur-begin-enum state)))
                                  (cscrape::maybe-namespace-symbol (p1-cur-namespace-tag state) end-symbol))
             :tag tag))
    (push (make-instance 'cscrape::completed-enum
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
           (cscrape::extract-function-name-from-signature signature-text tag)
         (declare (ignore function-name))
         (push (make-instance ',make-class
                :namespace% namespace :function-name% full-function-name
                :file% (tags:file% tag) :line% (tags:line% tag)
                :character-offset% (tags:character-offset% tag))
               (,accessor state))))))

(define-local-function-tag1 tags:cl-initializer-tag cscrape::expose-initializer p1-initializers)
(define-local-function-tag1 tags:cl-expose-tag cscrape::expose-expose p1-exposes)
(define-local-function-tag1 tags:cl-terminator-tag cscrape::expose-terminator p1-terminators)
(define-local-function-tag1 tags:cl-pregcstartup-tag cscrape::expose-pregcstartup p1-pregcstartups)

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
     :package-associations (nreverse (p1-package-associations state)))))
