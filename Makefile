PACKAGE = uptimes.el
EMACS_BATCH = HOME=/tmp/emacs-sandbox emacs -Q --batch

.PHONY: all
all:
	@echo "Byte-compiling $(PACKAGE)..."
	$(EMACS_BATCH) -f batch-byte-compile $(PACKAGE)

.PHONY: clean
clean:
	@echo "Cleaning elc files..."
	rm -f *.elc

### Makefile ends here
