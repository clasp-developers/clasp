(in-package :tags)

(defclass tags:tag ()
  ((file% :initarg :file% :reader tags:file%)
   (line% :initarg :line% :reader tags:line%)))

(defclass tags:source-tag (tag)
  ((character-offset% :initform nil :initarg :character-offset% :accessor tags:character-offset%)))

(defclass tags:forwards-tag (tag)
  ((forwards% :initarg :forwards% :accessor forwards%)))

;;; Static analyzer (GC layout) tags.
;;;
;;; Inner records used to carry :offset-base-ctype, which is always the
;;; same as their parent kind-tag's :stamp-key. Nested under :contains, the
;;; parent is implicit; consumers fetch the base ctype from
;;; (tags:stamp-key (tag% kind)) instead.

(defclass tags:variable-bit-array0 (tag)
  ((integral-value :initarg :integral-value :reader integral-value)
   (field-names :initarg :field-names :reader field-names)))

(defclass tags:variable-array0 (tag)
  ((field-names :initarg :field-names :reader field-names)))

(defclass tags:variable-capacity (tag)
  ((ctype :initarg :ctype :reader ctype)
   (length-field-names :initarg :length-field-names :reader length-field-names)
   (end-field-names :initarg :end-field-names :reader end-field-names)))

(defclass tags:variable-field (tag)
  ((offset-type-cxx-identifier :initarg :offset-type-cxx-identifier
                               :reader offset-type-cxx-identifier)
   #+(or)(ctype-key :initarg :ctype-key :reader ctype-key)
   (fixup-ctype-offset-type-key :initarg :fixup-ctype-offset-type-key
                                :reader fixup-ctype-offset-type-key)
   (fixup-ctype-key :initarg :fixup-ctype-key :reader fixup-ctype-key)
   (layout-offset-field-names :initarg :layout-offset-field-names
                              :reader layout-offset-field-names)))

(defclass tags:variable-field-only (tag)
  ((offset-type-cxx-identifier :initarg :offset-type-cxx-identifier
                               :reader offset-type-cxx-identifier)
   (fixup-type :initarg :fixup-type :reader fixup-type)))

(defclass tags:fixed-field (tag)
  ((offset-type-cxx-identifier :initarg :offset-type-cxx-identifier
                               :reader offset-type-cxx-identifier)
   (offset-ctype :initarg :offset-ctype :reader offset-ctype)
   (layout-offset-field-names :initarg :layout-offset-field-names
                              :reader layout-offset-field-names)))

(defclass kind-tag (tag)
  ((stamp-name :initarg :stamp-name
               :reader stamp-name)
   (stamp-key :initarg :stamp-key
              :reader stamp-key)
   (parent-class :initarg :parent-class
                 :reader parent-class)
   (lisp-class-base :initarg :lisp-class-base
                    :initform nil
                    :reader lisp-class-base)
   (root-class :initarg :root-class
               :reader root-class)
   (stamp-wtag :initarg :stamp-wtag
               :reader stamp-wtag)
   (definition-data :initarg :definition-data
                    :reader definition-data)
   ;; Inner records (fixed-field, variable-*) used to be sibling
   ;; top-level tags whose ownership was implicit via the most-recent
   ;; kind-tag in the stream. They are now nested explicitly.
   (contains :initarg :contains
             :initform '()
             :accessor tags:contains)))

(defclass tags:class-kind (kind-tag) ())

(defclass tags:container-kind (kind-tag) ())

(defclass tags:bitunit-container-kind (kind-tag)
  ((bitwidth :initarg :bitwidth :reader bitwidth)))

(defclass tags:templated-kind (kind-tag) ())

(defgeneric tags:identifier (tag))
(defmethod identifier ((tag t)) "")

(defgeneric tags:source-pos (tag))
(defmethod source-pos ((tag tag))
  (format nil "~a:~d" (file% tag) (line% tag)))
