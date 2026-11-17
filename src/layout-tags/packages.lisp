;;; This defines the shared subset of the TAGS and CSCRAPE packages that
;;; clasp-analyzer needs. clasp-scraper's own packages.lisp (loaded afterward,
;;; since clasp-scraper depends on this system) extends both packages further
;;; with its own C++-macro-tag classes and utility exports.

(defpackage "TAGS"
  (:use :cl)
  (:export
   #:tag
   #:source-tag
   #:identifier
   #:source-pos
   #:file%
   #:line%
   #:character-offset%
   #:forwards-tag
   #:forwards%
   ;; Static analyzer (GC layout) tags
   #:variable-bit-array0 #:integral-value #:field-names
   #:end-field-names #:length-field-names
   #:variable-array0 #:variable-capacity #:ctype
   #:offset-type-cxx-identifier #+(or)#:ctype-key
   #:fixup-ctype-offset-type-key #:fixup-ctype-key
   #:layout-offset-field-names #:variable-field-only #:fixup-type
   #:variable-field #:fixed-field #:offset-ctype
   #:class-kind #:stamp-name #:stamp-key
   #:parent-class #:lisp-class-base #:root-class
   #:stamp-wtag #:definition-data
   #:container-kind
   #:bitunit-container-kind #:bitwidth
   #:templated-kind
   #:contains))

(defpackage "CSCRAPE"
  (:use :cl)
  (:export
   #:write-sif-file
   #:read-sif-file))
