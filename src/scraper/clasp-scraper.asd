(asdf:defsystem #:clasp-scraper
  :description "Prototype reorganization of clasp-scraper: interprets tags into
declarative structures per-source-file as it scrapes, instead of emitting a
raw tag dump (.sif) per file and interpreting everything in one big global
pass at header-generation time.  Self-contained: does NOT depend on
clasp-scraper.  packages/foundation/parse/tags/extract-tags/sif-file/
conditions/sourcepos/interpret-tags/format/csubst/code-generator/scraper are
a maintained-by-hand fork of the identically-named files in src/scraper/ (see
packages.lisp for the maintenance tradeoff this implies); only the
interpretation layer (the single global INTERPRET-TAG dispatch in
interpret-tags.lisp) is unused here, replaced by pending/phase1/phase2."
  :depends-on (#:alexandria
               #:closer-mop
               #:eclector
               #:esrap
               #:ninja
               #:clasp-layout-tags)
  :serial t
  :components ((:file "packages")
               (:file "foundation")
               (:file "parse")
               (:file "tags")
               (:file "extract-tags")
               (:file "sif-file")
               (:file "conditions")
               (:file "sourcepos")
               (:file "interpret-tags")
               (:file "format")
               (:file "csubst")
               (:file "code-generator")
               (:file "scraper")
               (:file "pending")
               (:file "phase1")
               (:file "phase2")
               (:file "driver")))
