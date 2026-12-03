INCLUDES= util,x86,ll
CORE_SOURCES := solver.ml alias.ml backend.ml dce.ml constprop.ml

ARCHIVE_NAME := oat-compiler-src.zip

# diffent compilation cmd for Ocaml >= 4.08.1
# otherwise package `num` won't be correctly located
OCAMLNEW := $(shell expr `ocaml --version | sed -e 's/^.* //g' -e 's/\.\([0-9][0-9]\)/\1/g' -e 's/\.\([0-9]\)/0\1/g' -e 's/^[0-9]\{3,4\}$$/&00/'` \>= 40800)
ifeq "$(OCAMLNEW)" "1"
	LIBS = unix,str
	PKGS = -package num
else
	LIBS = unix,str,nums
	PKGS = 
endif

all: main.native

.PHONY: deps
deps:
	opam install --yes ocamlbuild menhir num ocamlfind

.PHONY: test test-strict regression check
test: main.native
	./main.native --test

test-strict: main.native
	./scripts/run-tests.sh

regression: main.native
	./tests/regression/run.sh

check: test-strict regression

.PHONY: main.native
main.native: $(CORE_SOURCES) ast.ml astlib.ml backend.ml driver.ml main.ml runtime.c progasts.ml layer_tests.ml testsuite.ml
	ocamlbuild -Is $(INCLUDES) $(PKGS) -libs $(LIBS) -pkg num main.native -use-menhir -yaccflag --explain

.PHONY: printanalysis.native
printanalysis.native: $(CORE_SOURCES) ast.ml astlib.ml backend.ml driver.ml main.ml runtime.c
	ocamlbuild -Is $(INCLUDES) $(PKGS) -libs $(LIBS) -pkg num printanalysis.native -use-menhir -yaccflag --explain


.PHONY: archive zip
archive: $(CORE_SOURCES)
	zip '$(ARCHIVE_NAME)' $(CORE_SOURCES)

zip: archive

.PHONY: clean
clean:
	ocamlbuild -clean
	rm -rf output a.out
	rm -f main.native main.byte printanalysis.native $(ARCHIVE_NAME)
