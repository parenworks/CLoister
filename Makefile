# CLoister Makefile - Common Lisp IRC server

SBCL := sbcl
TARGET := cloister
BUILD_SCRIPT := build.lisp
PREFIX := /usr/local
BINDIR := $(PREFIX)/bin

.PHONY: all build run test lint clean install help

all: build

build: $(TARGET)

$(TARGET): $(BUILD_SCRIPT) cloister.asd $(wildcard src/*.lisp)
	$(SBCL) --dynamic-space-size 1024 --non-interactive --load $(BUILD_SCRIPT)

run: build
	./$(TARGET) --host 127.0.0.1 --port 6667

test:
	$(SBCL) --non-interactive \
	  --eval '(progn (load (format nil "~a/quicklisp/setup.lisp" (sb-ext:posix-getenv "HOME"))) (push #p"$(CURDIR)/" asdf:*central-registry*) (ql:quickload :cloister/test) (uiop:symbol-call :cloister-tests :run-cloister-tests))'

lint:
	$(SBCL) --non-interactive \
	  --eval '(progn (load (format nil "~a/quicklisp/setup.lisp" (sb-ext:posix-getenv "HOME"))) (push #p"$(CURDIR)/" asdf:*central-registry*) (ql:quickload :cloister) (setq byte-compile-error-on-warn t) (dolist (f (directory "src/*.lisp")) (byte-compile-file f)))'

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
	@echo "  lint     - Byte-compile with warnings as errors"
	@echo "  clean    - Remove build artifacts"
