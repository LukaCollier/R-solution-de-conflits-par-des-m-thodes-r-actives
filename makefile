SRC = avions.ml scenarios.ml conflits.ml conflitsmagneto.ml traffic.ml io.ml main.ml
 
main: $(SRC)
	ocamlfind ocamlopt -package graphics,unix -linkpkg $(SRC) -o main
 
clean:
	rm -f *.cmi *.cmx *.cmo *.o main
 