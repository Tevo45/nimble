####

LISP:=sbcl --disable-debugger

PREFIX:=/usr
BINDIR:=$(PREFIX)/bin

build/nimble: $(SRC)
	$(LISP) \
		--eval '(asdf:load-asd (truename "nimble.asd"))' \
		--eval '(asdf:make "nimble")'

dependency-tree.png:
	$(LISP) \
		--eval '(asdf:load-system "asdf-dependency-graph")' \
		--eval '(asdf:load-asd (truename "nimble.asd"))' \
		--eval '(asdf-dependency-graph:generate "dependency-tree.png" "nimble" :maximum-depth 1)' \
		--quit

install: build/nimble
	install -m 755 build/nimble "$(BINDIR)/nimble"

uninstall:
	rm -f "$(BINDIR)/nimble"

clean:
	rm -rf build

.PHONY: clean uninstall
