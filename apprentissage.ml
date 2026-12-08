(*********************************************************************)
(*   Entrainement de la methode RL (sans affichage graphique)         *)
(*********************************************************************)

(* Usage :
     ./entrainement [nb_episodes]   entraine, ecrit qtable.txt et
                                    courbe_apprentissage.csv, puis evalue
     ./entrainement --test          rencontres a 2 avions
                                    (utilise qtable.txt)
   Fichiers produits : qtable.txt, courbe_apprentissage.csv (une ligne par
   episode) et courbe_evaluation.csv (politique gloutonne tous les 100
   episodes, trafic et graines fixes, avec aucune/dogo en reference). *)

open Avions

let dt = 1.
let duree_episode = 3600.        (* s simulees par episode *)
let epsilon_debut = 1.0
let epsilon_fin = 0.05
let fichier_csv = "courbe_apprentissage.csv"

type bilan = {
  mutable pertes : int;
  mutable arrivees : int;
  mutable echecs : int;
  mutable manoeuvres : int;
  mutable recompense : float;
}

let bilan_vide () =
  { pertes = 0; arrivees = 0; echecs = 0; manoeuvres = 0; recompense = 0. }

type methode = Aucune | Dogo | Rl of Conflitsrl.agent

(* un pas de simulation, comme Traffic.step_traffic, avec les recompenses *)
let pas (t : Traffic.traffic) methode paires (b : bilan) =
  (* 1. decision *)
  (match methode with
   | Aucune -> Array.iter (fun a -> a.evite <- false) t.avions
   | Dogo -> b.manoeuvres <- b.manoeuvres + Conflitsdogo.reagir t.avions
   | Rl ag -> b.manoeuvres <- b.manoeuvres + Conflitsrl.reagir_agent ag t.avions dt);
  (* 2. virage et deplacement *)
  Array.iter (fun a ->
    if a.id <> -1 then begin turn a dt (cap_voulu a); advance a dt end) t.avions;
  (* 3. sorties : bonus si sur la cible, penalite sinon *)
  Array.iteri (fun i a ->
    if a.id <> -1 && Traffic.a_quitte_secteur t a then begin
      let r =
        if norme (a.pos -| a.target) <= tolerance_sortie then begin
          b.arrivees <- b.arrivees + 1; Conflitsrl.bonus_arrivee
        end else begin
          b.echecs <- b.echecs + 1; Conflitsrl.penalite_echec
        end in
      b.recompense <- b.recompense +. r;
      (match methode with Rl ag -> Conflitsrl.terminer ag a.id r | _ -> ());
      t.avions.(i) <- avion_vide;
      t.nb_avions <- t.nb_avions - 1
    end) t.avions;
  (* 4. nouveaux avions *)
  Traffic.generate_traffic t dt;
  (* 5. pertes de separation : chaque paire penalisee une fois *)
  let courantes = Hashtbl.create 16 in
  List.iter (fun (a1, a2) ->
    let k = (min a1.id a2.id, max a1.id a2.id) in
    Hashtbl.replace courantes k ();
    if not (Hashtbl.mem paires k) then begin
      b.pertes <- b.pertes + 1;
      b.recompense <- b.recompense +. 2. *. Conflitsrl.penalite_perte;
      match methode with
      | Rl ag ->
          Conflitsrl.recompenser ag a1.id Conflitsrl.penalite_perte;
          Conflitsrl.recompenser ag a2.id Conflitsrl.penalite_perte
      | _ -> ()
    end) (Conflitsdogo.separation_perdue t.avions);
  courantes

let episode ~max_avions ~rayon ~lambda methode =
  let t = Traffic.create_traffic max_avions rayon lambda true "rl" in
  (match methode with Rl ag -> Conflitsrl.reinitialiser_episode ag | _ -> ());
  let b = bilan_vide () in
  let paires = ref (Hashtbl.create 16) in
  let temps = ref 0. in
  while !temps < duree_episode do
    paires := pas t methode !paires b;
    temps := !temps +. dt
  done;
  b

(* episodes a trafic fixe et graines fixes : sert a la courbe d'evaluation.
   L'etat du generateur aleatoire de l'entrainement est preserve. *)
let nb_eval = 5
let fichier_eval = "courbe_evaluation.csv"

let bilan_fixe methode =
  let etat = Random.get_state () in
  let tot = bilan_vide () in
  for k = 1 to nb_eval do
    Random.init (1000 + k);
    let b = episode ~max_avions:20 ~rayon:50. ~lambda:0.02 methode in
    tot.pertes <- tot.pertes + b.pertes;
    tot.arrivees <- tot.arrivees + b.arrivees;
    tot.echecs <- tot.echecs + b.echecs;
    tot.manoeuvres <- tot.manoeuvres + b.manoeuvres
  done;
  Random.set_state etat;
  tot

let ecrire_eval oc ep nom (b : bilan) =
  let sortis = b.arrivees + b.echecs in
  Printf.fprintf oc "%d,%s,%d,%d,%d,%d,%.2f\n%!" ep nom b.pertes b.arrivees
    b.echecs b.manoeuvres
    (if sortis = 0 then 0. else 100. *. float b.pertes /. float sortis)

(* politique gloutonne de l'agent, sans modifier la table *)
let bilan_glouton (ag : Conflitsrl.agent) =
  ag.apprend <- false;
  let b = bilan_fixe (Rl ag) in
  ag.apprend <- true;
  b

(*********************************)
(*         entrainement          *)
(*********************************)

let entrainer nb_episodes =
  Random.init 42;
  let ag = Conflitsrl.creer_agent () in
  ag.apprend <- true;
  let oc = open_out fichier_csv in
  output_string oc
    "episode,epsilon,lambda,max_avions,rayon,pertes,arrivees,echecs,\
     manoeuvres,decisions,recompense_par_avion\n";
  let oe = open_out fichier_eval in
  output_string oe
    "episode,methode,pertes,arrivees,echecs,manoeuvres,pertes_pour_100_avions\n";
  ecrire_eval oe 0 "aucune" (bilan_fixe Aucune);
  ecrire_eval oe 0 "dogo" (bilan_fixe Dogo);
  ecrire_eval oe 0 "rl" (bilan_glouton ag);
  for ep = 1 to nb_episodes do
    let p = float ep /. float nb_episodes in
    (* exploration decroissante sur 80 % des episodes *)
    ag.epsilon <-
      epsilon_fin +. (epsilon_debut -. epsilon_fin) *. max 0. (1. -. p /. 0.8);
    (* trafic de plus en plus dense sur la premiere moitie *)
    let densite = min 1. (2. *. p) in
    let max_avions = 5 + Random.int (6 + int_of_float (35. *. densite)) in
    let rayon = 30. +. Random.float 70. in
    let lambda = 0.005 +. Random.float (0.005 +. 0.03 *. densite) in
    ag.nb_decisions <- 0;
    let b = episode ~max_avions ~rayon ~lambda (Rl ag) in
    let sortis = b.arrivees + b.echecs in
    Printf.fprintf oc "%d,%.3f,%.4f,%d,%.0f,%d,%d,%d,%d,%d,%.2f\n"
      ep ag.epsilon lambda max_avions rayon b.pertes b.arrivees b.echecs
      b.manoeuvres ag.nb_decisions
      (if sortis = 0 then 0. else b.recompense /. float sortis);
    if ep mod 100 = 0 then begin
      Printf.printf "episode %5d  eps=%.2f  pertes=%3d  echecs=%3d  arrivees=%4d\n%!"
        ep ag.epsilon b.pertes b.echecs b.arrivees;
      Conflitsrl.sauvegarder ag Conflitsrl.fichier_qtable;
      ecrire_eval oe ep "rl" (bilan_glouton ag)
    end
  done;
  close_out oc;
  close_out oe;
  Conflitsrl.sauvegarder ag Conflitsrl.fichier_qtable;
  Printf.printf "Table Q sauvegardee dans %s, courbes dans %s et %s\n%!"
    Conflitsrl.fichier_qtable fichier_csv fichier_eval;
  ag

(*********************************)
(*          evaluation           *)
(*********************************)

(* memes graines pour chaque methode ; la politique RL est gloutonne *)
let evaluer ag =
  ag.Conflitsrl.apprend <- false;
  let nb = 20 in
  Printf.printf "\nEvaluation : %d episodes de %.0f s, lambda=0.02, rayon=50 NM\n"
    nb duree_episode;
  Printf.printf "%-8s %-11s %8s %9s %8s %11s\n"
    "methode" "avions max" "pertes" "arrivees" "echecs" "manoeuvres";
  List.iter (fun max_avions ->
    List.iter (fun (nom, m) ->
      let tot = bilan_vide () in
      for k = 1 to nb do
        Random.init (1000 + k);
        let b = episode ~max_avions ~rayon:50. ~lambda:0.02 m in
        tot.pertes <- tot.pertes + b.pertes;
        tot.arrivees <- tot.arrivees + b.arrivees;
        tot.echecs <- tot.echecs + b.echecs;
        tot.manoeuvres <- tot.manoeuvres + b.manoeuvres
      done;
      Printf.printf "%-8s %-11d %8d %9d %8d %11d\n%!"
        nom max_avions tot.pertes tot.arrivees tot.echecs tot.manoeuvres)
      [ ("aucune", Aucune); ("dogo", Dogo); ("rl", Rl ag) ])
    [ 10; 20; 40 ]

(*********************************)
(*   tests : rencontres a 2      *)
(*********************************)

(* (nom, depart a, cible a, depart b, cible b), rayon 50 NM, 200 kt *)
let scenarios = [
  ("face a face", { x = -50.; y = 0. }, { x = 50.; y = 0. },
                  { x = 50.; y = 0. }, { x = -50.; y = 0. });
  ("face a face decale", { x = -50.; y = 0. }, { x = 50.; y = 0. },
                  { x = 49.9; y = 3. }, { x = -49.9; y = -3. });
  ("croisement 90 deg", { x = -50.; y = 0. }, { x = 50.; y = 0. },
                  { x = 0.; y = -50. }, { x = 0.; y = 50. });
]

let test_rencontres () =
  let ag = Conflitsrl.charger Conflitsrl.fichier_qtable in
  List.iter (fun (scen, pa, ca, pb, cb) ->
    Printf.printf "-- %s\n" scen;
    List.iter (fun (nom, m) ->
      let t = Traffic.create_traffic 2 50. 0. true "rl" in
      t.avions.(0) <- generate_avion 0 200. (angle (ca -| pa)) ca pa;
      t.avions.(1) <- generate_avion 1 200. (angle (cb -| pb)) cb pb;
      t.nb_avions <- 2;
      (match m with Rl ag -> Conflitsrl.reinitialiser_episode ag | _ -> ());
      let bl = bilan_vide () and paires = ref (Hashtbl.create 4) in
      let dmin = ref infinity and temps = ref 0. in
      while t.nb_avions > 0 && !temps < 3000. do
        if t.avions.(0).id <> -1 && t.avions.(1).id <> -1 then
          dmin := min !dmin (dist t.avions.(0).pos t.avions.(1).pos);
        paires := pas t m !paires bl;
        temps := !temps +. dt
      done;
      Printf.printf "   %-7s distance minimale = %5.2f NM  pertes=%d arrivees=%d echecs=%d manoeuvres=%d\n%!"
        nom !dmin bl.pertes bl.arrivees bl.echecs bl.manoeuvres)
      [ ("aucune", Aucune); ("dogo", Dogo); ("rl", Rl ag) ]) scenarios

let () =
  if Array.mem "--test" Sys.argv then test_rencontres ()
  else begin
    let nb_episodes =
      if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 3000 in
    let ag = entrainer nb_episodes in
    evaluer ag
  end
