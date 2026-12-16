EMACS_BATCH = HOME=/tmp/emacs-sandbox emacs -Q --batch

.PHONY: all
all:
	@echo "Byte-compiling blogmore.el..."
	$(EMACS_BATCH) -f batch-byte-compile uptimes.el

.PHONY: clean
clean:
	@echo "Cleaning elc files..."
	rm -f *.elc

### Makefile ends here
