# CLoister Makefile - Common Lisp IRC server

SBCL := sbcl
TARGET := cloister
BUILD_SCRIPT := build.lisp
PREFIX := /usr/local
BINDIR := $(PREFIX)/bin
# WEB=0 leaves out the admin panel, and the need for Fluxion.
WEB ?= 1
SYSTEM := $(if $(filter 0,$(WEB)),cloister,cloister/web)
QL := --eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' \
      --eval '(dolist (dir (list "./" "../organon/" "../parsector/" "../Fluxion/")) (push (merge-pathnames dir (uiop:getcwd)) asdf:*central-registry*))'

.PHONY: all build run test lint clean install help

all: build

build: $(TARGET)

$(TARGET): $(BUILD_SCRIPT) cloister.asd $(wildcard src/*.lisp web/*.lisp web/static/*)
	CLOISTER_SYSTEM=$(SYSTEM) $(SBCL) --dynamic-space-size 1024 --non-interactive --load $(BUILD_SCRIPT)

run: build
	./$(TARGET) --host 127.0.0.1 --port 6667

test:
	$(SBCL) --non-interactive $(QL) \
	  --eval '(ql:quickload "$(SYSTEM)$(if $(filter 0,$(WEB)),/,-)test" :silent t)' \
	  --eval '(uiop:quit (if (uiop:symbol-call :cloister-tests :run-cloister-tests) 0 1))'

# Fails on any compiler warning or style-warning in cloister itself.
lint:
	$(SBCL) --non-interactive $(QL) \
	  --eval '(ql:quickload "$(SYSTEM)" :silent t)' \
	  --eval '(handler-bind (((and warning (not sb-kernel:redefinition-warning)) (lambda (c) (format *error-output* "~&~a~%" c) (uiop:quit 1)))) (asdf:load-system "$(SYSTEM)" :force (list "cloister" "$(SYSTEM)")))'

clean:
	rm -f $(TARGET)
	rm -rf ~/.cache/common-lisp/sbcl-*/**/cloister/

install: build
	install -d $(DESTDIR)$(BINDIR)
	install -m 755 $(TARGET) $(DESTDIR)$(BINDIR)/$(TARGET)

help:
	@echo "CLoister - Common Lisp IRC server"
	@echo ""
	@echo "Targets:"
	@echo "  all      - Build executable (default)"
	@echo "  build    - Build standalone executable"
	@echo "  run      - Build and run on port 6667"
	@echo "  test     - Run FiveAM test suite"
	@echo "  lint     - Compile with warnings as errors"
	@echo "  clean    - Remove build artifacts"
