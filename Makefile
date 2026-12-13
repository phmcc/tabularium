# Tabularium: tests, compilation, and the manual.
#
#   make check     lint, checkdoc, compile, and test, the tests on the
#                  compiled files
#   make check-all make check under each Emacs of $(EMACSES)
#   make test      run the ERT suite, once for each style of quotes
#   make compile   byte-compile each file alone, warnings as errors
#   make checkdoc  run checkdoc over every file of the package
#   make texi      export doc/manual.org to doc/tabularium.texi
#   make info      build the Info manual, doc/tabularium.info
#   make html      build the one-page HTML manual, doc/index.html
#   make docs      both of the above
#   make site      build the website, a page to a chapter, in doc/html
#   make lint      run package-lint over every file, as one package
#   make examples  build the manual's example databases in $(EXAMPLES)
#   make clean     remove what the targets above build, the Texinfo aside
#
# doc/tabularium.texi is generated but committed: MELPA and elpaca build
# the Info manual from it, and neither runs Org.  prelum, the package that
# documents these packages, exports it, numbering its cross-references,
# and builds the website from it; `M-x prelum-site-build' does the same
# from Emacs, and `M-x prelum-site-deploy' publishes the site.

EMACS    ?= emacs
MAKEINFO ?= makeinfo

# The Emacs programs under which `make check-all' checks the package, as
# EMACSES="emacs-29.4 emacs-30.2 emacs".
EMACSES  ?= $(EMACS)

# The styles of quotes in which the suite runs: curved, as Emacs shows
# messages where it can show the curved quotes, and straight, where it
# cannot.  A test that writes the quotes of a message by hand passes in
# one of the two and fails in the other.
QUOTING  ?= curve grave

LISP_DIR := lisp
LISP     := $(wildcard $(LISP_DIR)/*.el)
DOC_DIR  := doc
ORG      := $(DOC_DIR)/manual.org
TEXI     := $(DOC_DIR)/tabularium.texi
INFO     := $(DOC_DIR)/tabularium.info
HTML     := $(DOC_DIR)/index.html
CSS      := $(DOC_DIR)/manual.css
SITE     := $(DOC_DIR)/html

# The directory of prelum.el, as Elpaca builds it; prelum exports the
# manual to Texinfo and builds the website.
PRELUM   ?= $(HOME)/.emacs.d/elpaca/builds/prelum
PRELUM_BATCH = $(EMACS) -Q --batch -L $(PRELUM) -l prelum -f prelum-batch

# Where `make examples' builds the example databases of the manual.
EXAMPLES ?= $(HOME)/tabularium-examples

# The menus need hydra or transient, and the PostgreSQL backend emacsql;
# both keep `no-byte-compile', so they are not compiled.
ELS := $(filter-out $(LISP_DIR)/tabularium-menu.el $(LISP_DIR)/tabularium-db-postgresql.el,\
         $(LISP))

# Where package-lint is installed; elpaca's build directory by default.
PACKAGE_LINT_DIR ?= $(HOME)/.emacs.d/elpaca/builds/package-lint

.PHONY: all check check-all docs texi info html site test compile lint checkdoc \
        examples clean prelum

all: compile docs

# Compiled before the tests run, so that the suite runs on the compiled
# files, which it prefers where they are newer than their source.
check: lint checkdoc compile
	$(MAKE) --no-print-directory test

check-all:
	@for e in $(EMACSES); do \
	  echo "Checking under $$e"; \
	  $(MAKE) --no-print-directory check EMACS=$$e || exit 1; \
	done

docs: info html

texi: $(TEXI)
info: $(INFO)
html: $(HTML)

# prelum exports the manual as Org's Texinfo exporter does, but gives each
# cross-reference the number of the section it names, which Texinfo omits.
$(TEXI): $(ORG) | prelum
	$(PRELUM_BATCH) texinfo $(ORG)

$(INFO): $(TEXI)
	$(MAKEINFO) --no-split -o $@ $<

$(HTML): $(TEXI) $(CSS)
	$(MAKEINFO) --html --no-split --css-include=$(CSS) -o $@ $<

# The website, in doc/html: makeinfo writes a page to a chapter, and
# prelum adds the sidebar of contents, the search of the indices, and the
# theme, configured by the #+PRELUM_ keywords of doc/manual.org.
site: $(TEXI) | prelum
	MAKEINFO="$(MAKEINFO)" $(PRELUM_BATCH) build $(ORG)

prelum:
	@test -f $(PRELUM)/prelum.el || \
	  { echo "prelum.el is not in $(PRELUM); set PRELUM to its directory" >&2; exit 1; }

# The databases of the manual's examples and figures, from the schema
# files and rows in examples/.  They are not recorded in the
# registry; `tabularium-examples-build', called from Emacs, records them.
examples:
	$(EMACS) -Q --batch -L $(LISP_DIR) -l tabularium-examples \
	  --eval '(tabularium-examples-build "$(EXAMPLES)" t)'

# Newer files first: a `.elc' from an earlier compile would otherwise
# stand in for every edit made since.  The input is /dev/null, so that a
# test that asks a question fails at once rather than waiting.
test:
	@for style in $(QUOTING); do \
	  echo "Quotes in the style $$style"; \
	  $(EMACS) -Q --batch -L $(LISP_DIR) --eval "(setq load-prefer-newer t)" \
	    --eval "(setq text-quoting-style '$$style)" \
	    -l test/tabularium-ert.el \
	    -f ert-run-tests-batch-and-exit </dev/null || exit 1; \
	done

# Each file in an Emacs of its own: compiled after another has loaded
# the package, a file would pass while using variables before it
# declares them.
compile:
	@for f in $(ELS); do \
	  $(EMACS) -Q --batch -L $(LISP_DIR) --eval "(setq byte-compile-error-on-warn t)" \
	    -f batch-byte-compile $$f || exit 1; \
	done

# Every file against the main one: run on a file alone, package-lint takes
# that file for a package of its own, with its own prefix and no Emacs
# version, and reports nearly every line of it.
lint:
	$(EMACS) -Q --batch -L $(PACKAGE_LINT_DIR) -L $(LISP_DIR) -l package-lint \
	  --eval "(setq package-lint-main-file \"$(CURDIR)/$(LISP_DIR)/tabularium.el\")" \
	  -f package-lint-batch-and-exit $(LISP)

# Every file of the package, those not compiled included; any report
# fails the target.  The suite is left out, as the tools of the package
# archives leave it out: its docstrings name tests, not commands.
checkdoc:
	@out=$$(for file in $(LISP); do \
	  $(EMACS) -Q --batch --eval "(checkdoc-file \"$$file\")" 2>&1; done); \
	  if [ -n "$$out" ]; then echo "$$out"; exit 1; fi

clean:
	rm -f $(LISP_DIR)/*.elc $(INFO) $(HTML)
	rm -rf $(SITE)
