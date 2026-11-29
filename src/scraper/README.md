# The Clasp scraper

The scraper reads Clasp's and cando's preprocessed C++ source, finds the
macro-tagged declarations that expose C++ classes/functions/methods/symbols
to Lisp, and generates the C++ glue code (and, increasingly, declarative
Lisp data) that wires them together. It is the thing that makes
`LISP_CLASS(...)`, `CL_DEFUN`, `CL_DEFMETHOD`, `SYMBOL_EXPORT_SC_(...)`, and
similar macros in the C++ headers/sources actually mean something at
runtime, by turning them into real `expose_function`/`class_<T>::def`/
`wrap_function` calls, symbol tables, and GC type-stamp data.

Koga's `:generate-sif` and `:generate-headers` ninja rules are used during build,
invoking different entry points (see "Entry points" below).
See also the description in clasp-scraper.asd.

## Why it exists

Clasp exposes thousands of C++ classes and functions to Lisp. Hand-writing
the binding boilerplate for each one (symbol interning, package placement,
GC type-stamp assignment, single-dispatch method registration, etc.) would
be both enormous and a constant source of C++/Lisp drift. Instead, the
C++ source itself carries lightweight macro annotations (`LISP_CLASS`,
`CL_DEFUN`, `CL_DEFMETHOD`, `SYMBOL_EXPORT_SC_`, ...) right next to the
declarations they describe, and the scraper is the tool that reads those
annotations and generates everything downstream from them. The C++ source
is the single source of truth; the scraper's output is always regenerated,
never hand-edited.

## The scraper is not the analyzer

The scraper is distinct from the clasp-analyzer (in src/lisp/modules/clasp-analyzer).
The analyzer does a much more thorough analysis of Clasp's C++ sources, using
libclang rather than the C++ preprocessor. The analyzer can also only be run from
Clasp itself, because it uses the C++ libclang library. Overall, this means the
analyzer is much slower to run, so we don't run it on every build. The analyzer's
output includes the correct wtags and full slots of Lisp objects, which the
scraper cannot analyze: the scraper doesn't know about slots and uses a heuristic
for wtags.

The scraper's code generator does use the analyzer-generated clasp_gc.sif in order
to get that correct wtag information. In an imprecise build, where no analysis is
available, the scraper uses its own heuristics for wtags and does not know about
slots, which is okay since we only need slots for precise scraping.

## Principles of operation

### Macro tags, not C++ parsing

The scraper does not parse C++. The build's `scrape-pp` rule uses the C++
preprocessor (via `clang -E`) to create a preprocessed `.pp` file for each
C++ translation unit. The `LISP_CLASS` etc. macros expand, under `-DSCRAPING`,
to `BEGIN_TAG ... END_TAG`-delimited S-expression-ish
records rather than their real C++ definitions). The scraper's own
scanner/parser (`parse.lisp`, `extract-tags.lisp`, `tags.lisp`) finds and
parses those tag records directly out of the `.pp` text. Everything the
scraper knows about a class or function comes from the tag's own fields
(file/line, signature text, lambda-list, docstring, any name-override
tag immediately preceding it, the enclosing `namespace`/class context) —
never from actually understanding the surrounding C++.

### Two phases: per-file, then merge

For each preprocessed file, phase 1 (`phase1.lisp`) scans its tags in
order and builds the real, final CSCRAPE objects (functions, methods,
symbols, enums, package associations, ...) using only *that file's* own
tags and latched modifier state — nothing from any other file. This is
possible because of two conventions, both checked empirically against the
whole tree: every method's `CL_DEFMETHOD` sits in the same translation unit
as its class's `LISP_CLASS`, and every namespace used in a tag has its
`NAMESPACE_PACKAGE_ASSOCIATION` in that same unit. (If the scraper can't
determine the package a symbol belongs to because there is no
`NAMESPACE_PACKAGE_ASSOCIATION` in the translation unit, it signals an
error. This should not happen because the associations are all in headers,
but it's not backed by the C++ language as some of these guarantees are.)

Two categories genuinely cannot be resolved per-file and are deferred as
`pending.lisp` records: **classes** (need the separate static analyzer's
GC-layout data, plus cross-file redeclaration dedup when a header is
`#include`d by many translation units) and **symbols** (a symbol can be
declared in one file and shadowed/referenced in another with no
structural link forcing co-location).

Phase 2 (`phase2.lisp`, `merge-units`) merges every file's output: it folds
duplicate class declarations together, resolves each method's class
reference (`pending.lisp`'s whole reason for existing), and drops
`expose-symbol` entries that are true repeats of one already seen — the
common case being the same tag, living in a shared header, recurring once
per translation unit that `#include`s it. "True repeat" is a narrower test
than it looks, though: `check-symbol-against-previous` keys on
`package%`/`lisp-name%` *and* `c++-name%` together, not just the first two,
because a few Lisp-visible names genuinely have more than one distinct
C++ identity behind them on purpose — e.g. `COMMON-LISP:COMPLEX` has both
a class's own `CXX-NAME`-bearing exposition and a separate, plain
`SYMBOL_EXTERNAL` tag whose `C++-NAME%` defaults to its own `lisp-name%`,
and each needs its own `_sym_<c++-name>` extern declaration downstream
(`generate-code-for-symbols`) — dropping either in favor of the other
breaks any C++ code that references the one that got dropped. Within a
single `c++-name%`, repeats are still validated for consistency (a warning
fires if export/shadow status disagrees across them) before being dropped.
Consumers that only care about the final *Lisp-visible* name rather than
C++ identity (e.g. a `DEFPACKAGE` `:export` clause) can still see two
entries collapse to one lispified name and may need their own narrower
dedup on top of this — see `collect-package-symbol-names`/
`collect-package-exports` in `code-generator.lisp` for the pattern.

### Stamp arithmetic

Every GC-managed type gets a numeric "stamp" (`stamp%`), assigned by
walking classes in base-before-subclass order (`sort-classes-by-inheritance`)
and incrementing a counter; a class's final header/typeq *value* also
depends on its "wtag" (a small tag distinguishing ordinary header-tagged
objects from "rack"-based ones like `Instance`/`FuncallableInstance`/
`clbind::ClassRep` from GC-pointer-tagged ones, etc. — `stamp-value`,
`class-wtag`). `highest-stamp-class` finds the highest-stamped descendant
of a class (used for "is X one of these contiguous subclasses" range
checks) — when consuming its result, always use `(stamp-value high-class)`
on the *class it returns*, not a bare call to `adjust-stamp` on the raw
stamp value with a default wtag; the two can legitimately differ for
rack-based classes. (`generate-gc-typeq`'s own C++ macro arguments get
this wrong too, harmlessly, since the real runtime value for that specific
macro comes from a separately-instantiated C++ template that ignores its
arguments — see the comment on `generate-code-for-type-map` for the full
story. Anything that actually *uses* the scraper's number, rather than
just producing a C++ macro call whose argument is cosmetic, needs it
right.)

## Available tags

All of these are defined in `include/clasp/core/scrape.h`. Under
`-DSCRAPING` each expands to a `BEGIN_TAG ...`-delimited record the
scraper's scanner finds in the `.pp` text (see "Macro tags, not C++
parsing" above); in a normal (non-scraping) compile every one of them
expands to nothing (or, for `INTERN_`, to a plain C++ expression) — they
cost nothing at runtime beyond what they annotate. Several take no
arguments and modify whatever declaration comes immediately after them in
the same file (`CL_NAME`, `CL_LAMBDA`, `CL_DOCSTRING`, etc.) — these are
the per-file "latched modifier state" `phase1.lisp` reads off `p1-cur-*`
slots and applies to the next `CL_DEFUN`/`CL_DEFMETHOD`/etc. it sees, then
resets.

### Functions and methods

- **`CL_DEFUN`** — precedes a free C++ function exposed as an ordinary
  Lisp function. Its Lisp name/package default to the function's own C++
  name, namespace-mapped and split on `__` (e.g. `core__arrayp` →
  `CORE:ARRAYP`) unless overridden by a preceding `CL_NAME`/
  `CL_LISPIFY_NAME`/`CL_PKG_NAME`.
- **`CL_DEFUN_SETF`** — same, but registered as `(setf <name>)`.
- **`CL_DEFMETHOD`** — precedes a C++ method (inside a `LISP_CLASS`-tagged
  class body) exposed as a Lisp single-dispatch method/generic function.
  Single-dispatch methods share one *global* generic-function namespace —
  see "Two phases" above and `method-registered-names`
  (`code-generator.lisp`) for what happens when two classes expose a
  same-named method.
- **`CL_DEF_CLASS_METHOD`** — precedes a C++ *static* method exposed as a
  plain Lisp function (via `expose_function`, exactly like `CL_DEFUN` —
  not through the single-dispatch generic-function machinery, so it never
  needs — or gets — collision renaming). Typically used for constructors
  (e.g. `NativeVector_int_O::make()`).
- **`CL_EXTERN_DEFUN(pointer)`** / **`CL_EXTERN_DEFMETHOD(type, pointer)`**
  — expose a function/method that isn't itself written as ordinary Clasp
  C++ (most commonly a pointer into an external library like LLVM, often
  cast to disambiguate an overload: `CL_EXTERN_DEFUN((std::string(*)
  (llvm::StringRef))&llvm::Triple::normalize)`). `CL_EXTERN_DEFMETHOD`'s
  `type` is the Lisp class the method dispatches on.
- **`CL_METHOD_OVERLOAD`** — marks a method as a template-specialized
  override of a virtual method (used throughout `array.h`'s typed-array
  template hierarchy). Currently a complete no-op for the scraper — its
  tag-emission line is commented out in `scrape.h` — present as an
  in-source marker only.

### Classes

- **`LISP_CLASS(namespace, package, class, lisp-name, base)`** — exposes a
  C++ class as a Lisp class. Emits the class's own `DETAILED_SYMBOL_
  EXPORT_SC_` automatically, so a class's own symbol is always exported —
  no separate `SYMBOL_EXPORT_SC_` is needed for it. `base` is the C++
  parent class, used for stamp-range/inheritance ordering
  (`sort-classes-by-inheritance`, `highest-stamp-class`).
- **`LISP_ABSTRACT_CLASS(...)`** — identical to `LISP_CLASS` at the
  scraper-tag level (same `LISP_CLASS_TAG` fields); the distinction is
  purely a documentation convention on the C++ side (marking a class not
  meant to be directly instantiated, e.g. `DerivableCxxObject_O`), not
  something the scraper or its generated code treats differently.
- **`LISP_EXTERNAL_CLASS(namespace, package, cxx-type, class, lisp-name,
  base)`** — exposes a *foreign* C++ type (not one of Clasp's own
  `_O`-suffixed object hierarchy, e.g. `llvm::LLVMContext`) via a wrapper
  class (`class` — conventionally `*_O` too, e.g. `LLVMContext_O`)
  wrapping `cxx-type`. One extra parameter versus `LISP_CLASS` (the
  foreign type being wrapped).
- **`LISP_META_CLASS(...)`** — precedes a class tag, overriding its
  metaclass (default is `STANDARD-CLASS` via the usual `CLASS`/
  `BUILT-IN-CLASS`/etc. machinery). See
  `*synthetic-metaclasses*`/`make-synthetic-metaclass` (`interpret-tags.lisp`).

### Naming, lambda-list, and documentation modifiers

All of these precede (and apply to) the very next `CL_DEFUN`/
`CL_DEFUN_SETF`/`CL_DEFMETHOD`/`CL_EXTERN_DEFUN`/`CL_EXTERN_DEFMETHOD`/
`LISP_CLASS`/etc. in the same file.

- **`CL_NAME(...)`** / **`CL_LISPIFY_NAME(...)`** — override the default
  namespace-derived Lisp name. See `PACKAGED-NAME`'s per-tag dispatch in
  `format.lisp` for the exact string-format rules each accepts (a bare
  name, a `PKG:NAME`, or — `CL_LISPIFY_NAME` only — a `CLASS/NAME` method
  qualifier).
- **`CL_PKG_NAME(package, name)`** — override just the package (keeping
  the name as given, already lispified — no `__`-splitting or further
  transformation).
- **`CL_LAMBDA(...)`** — override the auto-derived lambda-list (normally
  parsed straight from the C++ signature).
- **`CL_DECLARE(...)`** — a Lisp `declare` form to attach to the
  generated function.
- **`CL_DOCSTRING(...)`** / **`CL_DOCSTRING_LONG(...)`** — short/long
  docstring text (`DOCGROUP`-wrapped `BEGIN_TAG ... END_TAG` with the
  docstring as literal content between them, not a macro argument).
- **`CL_UNWIND_COOP(...)`** — marks the function as cooperating with
  (non-local) unwind in some specific way the generated C++ glue needs to
  know about; see `generate-code`'s consumption of `unwind-coop%`.
- **`CL_PRIORITY(...)`** — overrides initialization-order priority for
  pre-GC-startup/initializer functions.

### Symbols and packages

- **`SYMBOL_SC_(package, name)`** — intern `name` in `package`, *not*
  exported (`SYMBOL_INTERNAL` tag; `exported%` NIL). Needed whenever Lisp
  source compiled later references a symbol the C++ bootstrap doesn't
  otherwise create via `CL_DEFUN`/`LISP_CLASS`/etc.
- **`SYMBOL_EXPORT_SC_(package, name)`** / **`SYMBOL_EXPORT(package,
  name)`** — intern and export `name` in `package` (`SYMBOL_EXTERNAL` tag;
  identical macros, two historical names for the same thing).
- **`SYMBOL_SHADOW_EXPORT_SC_(package, name)`** — like
  `SYMBOL_EXPORT_SC_`, but also adds `name` to `package`'s `:shadow` list
  (`SYMBOL_SHADOW_EXTERNAL`, a subtype of the plain external tag) — for a
  name that needs to shadow an inherited (typically `COMMON-LISP`) symbol
  of the same spelling while still being externally visible, e.g. Gray
  streams' `CLOSE`/`STREAMP`/etc.
- **`DETAILED_SYMBOL_EXPORT_SC_(package, cxx-name, name)`** — like
  `SYMBOL_EXPORT_SC_`, but with the C++ identifier (`cxx-name`) given
  separately from the Lisp-visible `name` — what `LISP_CLASS`/etc. emit
  automatically for a class's own symbol; rarely written directly.
- **`INTERN_(namespace, name)`** — both declares `name` as an exported
  symbol in `namespace`'s associated package (a `SYMBOL_INTERN` tag, a
  subtype of the external-symbol tag) *and*, in a normal compile, expands
  to a C++ expression referencing that symbol's already-interned object
  (`namespace::_sym_name`) — so it doubles as a value you can call
  `->defparameter(...)`/etc. on immediately, e.g. `INTERN_(comp,
  STARuse_compile_file_parallelSTAR)->defparameter(_lisp->_true())`.
- **`CL_DEFCONSTANT_INT(namespace, symbol, value)`** — declares `symbol` (via
  a composed `INTERN_(namespace, symbol)`) and gives it an integer value:
  in a normal compile, `symbol->defconstant(core::clasp_make_fixnum(value))`;
  for the scraper, an additional `CL_DEFCONSTANT_INT_TAG` carrying that same
  `value`, already macro-expanded before stringification (so a
  macro-valued `value`, e.g. `FIXNUM_SHIFT`, captures its numeric expansion,
  not its name — see `CLASP_XSTR`). Decimal, `0x`/`0X` hex, `0b`/`0B`
  binary, and leading-zero octal literals are all supported, with an
  optional leading `+`/`-` and an optional `u`/`U`/`l`/`L` suffix (any
  order/repetition) — no digit separators (`'`) or expressions;
  `PARSE-CXX-INTEGER` (`interpret-tags.lisp`) parses it in phase 1. This
  covers every `value` that's a literal integer or preprocessor-visible macro,
  but not anything else, e.g. enum constants. When `PARSE-CXX-INTEGER` can't
  parse `value`, phase 1 silently reclassifies the tag as a `CL_DEFPARAMETER`
  instead of erroring. (The actual C++ still defines a constant.)
  Feeds a `(defconstant ...)` into `runtime_variables_scraped.lisp` when
  parseable.
- **`CL_DEFPARAMETER(namespace, symbol, expression)`** — same shape as
  `CL_DEFCONSTANT_INT`, but the scraper never looks at `expression` at
  all: in a normal compile it's `symbol->defparameter(expression)`
  (value set unconditionally, entirely on the C++ side); the scraper side
  only needs to mark `symbol` special for the compiler, so it feeds a
  bare `(defvar symbol)` into `runtime_variables_scraped.lisp` instead.
- **`NAMESPACE_PACKAGE_ASSOCIATION(namespace, package-token, package-name)`**
  — the dual-purpose tag covered in "Two phases" above: associates a C++
  namespace with a Lisp package name (used by every other tag's
  namespace-derived name resolution) *and* registers that package for
  `DEFPACKAGE` generation, in one step. `package-token` becomes a usable
  C++ identifier for that package elsewhere (e.g. `ClPkg`, `CorePkg`,
  passed as the `package` argument to other tags).
- **`PACKAGE_USE(name)`** / **`PACKAGE_NICKNAME(name)`** /
  **`PACKAGE_SHADOW(name)`** — modifier tags, latched the same way as the
  naming modifiers above, but consumed by the *next*
  `NAMESPACE_PACKAGE_ASSOCIATION` rather than a function/class tag. Each
  may be repeated to add multiple entries (see `SB-BSD-SOCKETS`'s two
  `PACKAGE_USE` calls in `include/clasp/sockets/socketsPackage.h` for an
  example of a package built entirely this way, with no classes/functions
  of its own).

### Enums and GC-only types

- **`CL_BEGIN_ENUM(type, symbol, description)`** / **`CL_VALUE_ENUM(symbol,
  value)`** / **`CL_END_ENUM(symbol)`** — declare a
  `SymbolToEnumConverter`-style Lisp-visible enum: one `CL_BEGIN_ENUM`,
  then one `CL_VALUE_ENUM` per value, then `CL_END_ENUM`. `symbol` is, by
  convention, an already-interned symbol's backing C++ variable
  (`_sym_<name>`, optionally `namespace::`-qualified), and the scraper
  also feeds a bare `(defvar ...)` for it into
  `runtime_variables_scraped.lisp`, resolving its package from the
  surrounding C++ `namespace` block's `NAMESPACE_PACKAGE_ASSOCIATION`.
- **`GC_MANAGED_TYPE(...)`** — declares a GC-managed C++ type that needs a
  stamp but has no Lisp-visible class of its own (no `LISP_CLASS`) —
  rare; see `src/gctools/memoryManagement.cc` for an in-tree example.

### Lifecycle markers

- **`CL_PRE_GC_STARTUP`** / **`CL_INITIALIZER`** / **`CL_EXPOSE`** /
  **`CL_TERMINATOR`** — precede a function that should run during a
  specific bootstrap phase (before the GC is up, during normal
  initialization, during the expose-classes-and-methods pass, and at
  shutdown, respectively). Collected into
  `pre_gc_startup_inc.h`/`initializers_inc.h`/`expose_inc.h`/
  `terminators_inc.h` (see "What it generates" below).

## Entry points

Two functions, called by name from koga's generated ninja rules:

- **`CSCRAPE:GENERATE-SIF`** (`out in`, `scraper.lisp`) — phase 1 for one
  file: scan `in` (a preprocessed `.pp` file), build its `FILE-UNIT`, write
  it to `out`. This is koga's `generate-sif` ninja rule, run once per
  scraped source file (`$lisp --script generate-sif.lisp $out $in`).
- **`CSCRAPE:GENERATE-HEADERS`** (`use-precise config clasp-code-path
  clasp-sys-path &rest sif-files`, `scraper.lisp`) — phase 2: read every
  `FILE-UNIT` in `sif-files` (plus the static analyzer's flat `.sif`, told
  apart from the `FILE-UNIT`s by content via `unit-file-p`, not position),
  merge them, and generate every output file. This is koga's
  `generate-headers` rule, run once per build variant.

Which C++/Lisp source files actually get scraped is controlled by
`(k:recurse ...)` in `src/cscript.lisp` (which directories are scanned) and
the `(k:sources :scraper ...)` form in the same file (which generated
output filenames koga should expect and wire into the `:generate-headers`
ninja rule's output list — see `src/koga/target-sources.lisp`'s
`add-target-source :after` hooks: a `.lisp`-extension entry there flows
into `scraper-lisp-sources`, a `.h`/`.cc` entry into
`scraper-headers`/`scraper-precise-headers`, with no `ninja.lisp`/
`configure.lisp` changes needed for either).

To run the pipeline standalone (e.g. for debugging, without a full ninja
invocation) from a build directory with `.pp` files already present:

```lisp
(asdf:load-system :clasp-scraper)
(let* ((pp-files (directory "boehmprecise/**/*.pp"))
       (units (loop for pp in pp-files
                     collect (cscrape::interpret-file-tags
                               (cscrape::process-all-recognition-elements
                                 (cscrape::read-entire-file pp))
                               pp)))
       (analyzer-tags (tags:read-sif-file "../src/analysis/clasp_gc.sif")))
  (multiple-value-bind (packages-to-create functions setf-functions symbols
                         classes gc-managed-types enums pregc init expose
                         term forwards)
      (cscrape::merge-units units analyzer-tags)
    ...))
```

Run this from the variant's build directory (e.g. `build/boehmprecise/`),
not the repo root — the `.pp` files' own `#include` lines are relative to
wherever the real build runs the scraper from, and resolving them from the
wrong directory makes most files fail to scan with a misleading "file does
not exist" error rather than an informative one.

## What it generates

C++ glue (always; `use-precise` adds a couple more for the precise-GC
build): `header_includes_inc.h`, `init_classes_inc.h`, `init_functions_inc.h`,
`enum_inc.h`, `pre_gc_startup_inc.h`, `initializers_inc.h`, `expose_inc.h`,
`terminators_inc.h`, `source_info_inc.h`, `symbols_scraped_inc.h`,
`rename-methods.sexp` (the easy/hard single-dispatch-method collision
renames — see `generate-rename-methods`), `c-wrappers.h`, and (when
`use-precise`) `clasp_gc.cc`.

Declarative Lisp:
`runtime_packages_scraped.lisp`, `cxx_classes_scraped.lisp`,
`runtime_functions_scraped.lisp`, `type_map_scraped.lisp`
(`generate-code-for-runtime-info` and its four
`generate-code-for-{runtime-packages,cxx-classes,runtime-functions,
type-map}` helpers, `code-generator.lisp`), plus
`runtime_variables_scraped.lisp` (`generate-code-for-runtime-variables`,
one `defconstant`/bare `defvar` per `CL_DEFCONSTANT_INT`/`CL_DEFPARAMETER`
tag). These provide a Lisp-comprehensible definition of Clasp as it exists
before loading any Lisp code, which is used by cross-clasp to build the
target environment for build.

## Limitations

- **CLBIND-exposed packages/classes/functions are structurally invisible.**
  A handful of packages (`AST-TOOLING`, `CLANG-AST`, `CLANG-COMMENTS`,
  and the bulk of `LLVM-SYS`'s historical growth) are
  exposed via clbind's runtime fluent registration API
  (`clbind::class_<T>().def(...)`, `clbind::package_(...)`) rather than the
  scraper's macro tags. Nothing announces these to the scraper at all —
  there is no tag to find — so the scraper's own long-standing C++ codegen
  has never seen them either; this is not specific to the new Lisp-info
  outputs.
- **Hand-written `_lisp->makePackage(...)` calls are also invisible,** for
  the same reason: no tag announces them. `CMPREF` (`src/core/lisp.cc`) is
  still hand-made this way and would need `NAMESPACE_PACKAGE_ASSOCIATION`
  to become scraper-visible.
- **Plain interned-but-not-exported symbols** (`SYMBOL_SC_`/`SYMBOL_INTERNAL`
  tags, e.g. `CORE:*DOCUMENTATION-POOL*`, `CORE:*ECHO-REPL-READ*`,
  `CORE:QUASIQUOTE`) are folded into the generated `:export` clause rather
  than a separate `:intern` clause (`collect-package-interns`,
  `generate-code-for-runtime-packages`) — correct enough for every consumer
  so far, but it does mean the generated package definition over-exports
  relative to what the real pidgin-booted image would show.
- **No feature/variable/FFI-type-spec output.** `features.sexp`,
  `runtime-variables.lisp`, LLVM's C++ data-structure info, and FFI's
  foreign-type specs remain pidgin-only; nothing here attempts them.
