####

LISP:=sbcl --disable-debugger

nimble: $(SRC)
	$(LISP) \
		--eval '(asdf:load-asd "nimble.asd")' \
		--eval '(asdf:make "nimble")'
