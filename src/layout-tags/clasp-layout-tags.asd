(asdf:defsystem #:clasp-layout-tags
  :description "The tag superclass and GC-layout-describing tag subclasses (class-kind,
container-kind, bitunit-container-kind, templated-kind, fixed-field, variable-*, forwards-tag),
plus the generic .sif read/write machinery, shared between clasp-scraper (which interprets
this data to generate code) and clasp-analyzer (which produces it from a libclang pass over
the C++ headers)."
  :depends-on (#:closer-mop
               #:ninja)
  :serial t
  :components ((:file "packages")
               (:file "tags")
               (:file "sif-file")))
