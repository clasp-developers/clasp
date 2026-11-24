(asdf:defsystem #:clasp-scraper
  :description "Scrapes C++ source for macro tags and generates the Lisp
binding code that exposes them, in two phases: each preprocessed file is
scraped and locally interpreted into a FILE-UNIT as it's read
(CSCRAPE:GENERATE-SIF, phase1.lisp), then every file's FILE-UNIT is merged
into one declarative description and used to generate code
(CSCRAPE:GENERATE-HEADERS, phase2.lisp) -- rather than every file producing a
raw tag dump that one single global pass interprets all at once.  GENERATE-SIF
and GENERATE-HEADERS keep those names because koga's ninja rules call them by
name (see src/koga/scripts.lisp); everything else in scraper.lisp/phase1.lisp/
phase2.lisp/pending.lisp is new.  packages/foundation/parse/tags/extract-tags/
sif-file/conditions/sourcepos/interpret-tags/format/csubst/code-generator are
a maintained-by-hand fork of the identically-named files that used to live in
the original, now-replaced clasp-scraper (see packages.lisp for the
maintenance tradeoff this implies)."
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
               (:file "pending")
               (:file "phase1")
               (:file "phase2")
               (:file "scraper")))
