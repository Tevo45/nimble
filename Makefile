####

LISP:=sbcl

gone: $(SRC)
	$(LISP) --eval '(asdf:make "gone")'
