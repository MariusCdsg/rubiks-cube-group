
OCAMLC = ocamlc
SRC = src
OCAMLFLAGS = -I $(SRC)

SOURCES = \
	$(SRC)/utils.ml \
	$(SRC)/exp.ml \
	$(SRC)/permutations.ml \
	$(SRC)/cube3.ml \
	$(SRC)/cuben.ml \
	$(SRC)/main.ml

CMO = $(SOURCES:.ml=.cmo)

PROG = prog_main

TESTSOURCES = \
	$(SRC)/utils.ml \
	$(SRC)/exp.ml \
	$(SRC)/permutations.ml \
	$(SRC)/cube3.ml \
	$(SRC)/cuben.ml \
	$(SRC)/tests.ml

TESTCMO = $(TESTSOURCES:.ml=.cmo)

TESTPROG = prog_test

.PHONY: all clean rebuild

all: $(PROG) $(TESTPROG)

$(PROG): $(CMO)
	$(OCAMLC) $(OCAMLFLAGS) -o $@ unix.cma $(CMO)

$(TESTPROG): $(TESTCMO)
	$(OCAMLC) $(OCAMLFLAGS) -o $@ $(TESTCMO)

$(SRC)/%.cmo: $(SRC)/%.ml
	$(OCAMLC) $(OCAMLFLAGS) -c $<

clean:
	rm -f $(SRC)/*.cmo $(SRC)/*.cmi $(PROG) $(TESTPROG)

rebuild: clean all
