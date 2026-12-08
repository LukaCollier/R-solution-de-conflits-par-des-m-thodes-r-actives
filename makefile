make:
	ocamlfind ocamlopt -package graphics,unix -linkpkg avions.ml conflitsdogo.ml conflitsmagneto.ml conflitsrl.ml io.ml traffic.ml main.ml -o simu

# entrainement de la methode RL (sans graphisme) : ./entrainement [nb_episodes]
train:
	ocamlfind ocamlopt -package unix -linkpkg avions.ml conflitsdogo.ml conflitsmagneto.ml conflitsrl.ml traffic.ml apprentissage.ml -o entrainement

clean:
	rm -f *.cmi *.cmo simu *.cmx *.o
	rm -f entrainement
