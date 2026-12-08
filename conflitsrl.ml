(*********************************************************************)
(*  Methode par apprentissage par renforcement (Q-learning tabulaire) *)
(*********************************************************************)

(* Principe :
   - une seule politique partagee par tous les avions (chaque avion est un agent
     qui ne regarde que sa situation locale) ;
   - un avion ne decide que lorsqu'un conflit est prevu sur sa route DIRECTE vers
     la cible (meme detection que dogo), puis toutes les [periode_decision] s
     tant que le conflit dure ; sinon il vole direct ;
   - action = cap direct vers la cible + un decalage de 0, +-30, +-60 ou +-90 deg ;
   - recompenses : perte de separation (penalite), sortie sur la cible (bonus),
     sortie ailleurs (penalite) ;
   - apprentissage : Q-learning "semi-markovien" (le temps entre deux decisions
     varie), table Q partagee, sauvegardee dans un fichier texte. *)

open Avions

(*********************************)
(*          parametres           *)
(*********************************)

let horizon = Conflitsdogo.horizon        (* 600 s *)
let periode_decision = 10.                (* s entre deux decisions en conflit *)
let gamma = 0.95                          (* actualisation par periode de decision *)
let alpha_min = 0.05                      (* taux d'apprentissage plancher *)

let penalite_perte = -100.                (* par paire passee sous 5 NM, pour chaque avion *)
let bonus_arrivee = 20.                   (* sortie a moins de 1 NM de la cible *)
let penalite_echec = -50.                 (* sortie ailleurs *)
let cout_deviation = 0.                   (* par seconde hors route directe (desactive) *)

let fichier_qtable = "qtable.txt"

(*********************************)
(*           actions             *)
(*********************************)

let deg = pi /. 180.
let decalages = [| 0.; 30. *. deg; -30. *. deg; 60. *. deg; -60. *. deg;
                   90. *. deg; -90. *. deg |]
let nb_actions = Array.length decalages

(*********************************)
(*      encodage de l'etat       *)
(*********************************)

(* tailles de chaque composante de l'etat *)
let nb_gisement = 8     (* ou est l'intrus, par rapport au cap direct : 8 secteurs de 45 deg *)
let nb_route = 4        (* route de l'intrus : meme sens / face a face / croise d'un cote / de l'autre *)
let nb_tcpa = 4         (* temps avant plus proche passage *)
let nb_dcpa = 3         (* distance prevue au plus proche passage *)
let nb_ecart = 5        (* ecart entre le cap actuel et le cap direct *)
let nb_retard = 2       (* l'avion arrive-t-il apres l'intrus au croisement ? *)
let nb_multi = 2        (* un seul intrus ou plusieurs *)

let nb_etats =
  nb_gisement * nb_route * nb_tcpa * nb_dcpa * nb_ecart * nb_retard * nb_multi

let bin_gisement t =
  let i = int_of_float (floor ((normalise t +. pi) /. (pi /. 4.))) in
  max 0 (min (nb_gisement - 1) i)

let bin_route delta =
  let d = abs_float (normalise delta) in
  if d < 45. *. deg then 0
  else if d > 135. *. deg then 1
  else if normalise delta > 0. then 2
  else 3

let bin_tcpa t =
  if t < 60. then 0 else if t < 180. then 1 else if t < 360. then 2 else 3

let bin_dcpa d = if d < 1.5 then 0 else if d < 3. then 1 else 2

let bin_ecart e =
  let e = normalise e in
  if e < -45. *. deg then 0
  else if e < -15. *. deg then 1
  else if e <= 15. *. deg then 2
  else if e <= 45. *. deg then 3
  else 4

(* conflit le plus urgent de la route directe de a : (intrus, tcpa, dcpa, nb conflits) *)
let conflit_urgent avions a =
  let direct = { a with cap = cap_vers_cible a } in
  let best = ref None and nb = ref 0 in
  Array.iter (fun b ->
    if b.id <> -1 && b.id <> a.id then
      match Conflitsdogo.conflit direct b horizon with
      | None -> ()
      | Some (t, d) ->
          incr nb;
          (match !best with
           | Some (_, t0, _) when t0 <= t -> ()
           | _ -> best := Some (b, t, d))) avions;
  match !best with
  | None -> None
  | Some (b, t, d) -> Some (direct, b, t, d, !nb)

let encode_etat a (direct, b, t, d, nb) =
  let cd = direct.cap in
  let g = bin_gisement (angle (b.pos -| a.pos) -. cd)
  and r = bin_route (b.cap -. cd)
  and tc = bin_tcpa t
  and dc = bin_dcpa d
  and e = bin_ecart (a.cap -. cd)
  and rt = if Conflitsdogo.en_retard direct b then 1 else 0
  and m = if nb >= 2 then 1 else 0 in
  ((((((g * nb_route + r) * nb_tcpa + tc) * nb_dcpa + dc) * nb_ecart + e)
     * nb_retard + rt) * nb_multi + m)

(*********************************)
(*        agent et table Q       *)
(*********************************)

(* transition en attente d'un avion : etat, action, recompenses cumulees,
   instant de la decision *)
type memoire = {
  mutable en_attente : bool;
  mutable s : int;
  mutable act : int;
  mutable r : float;
  mutable t0 : float;
  mutable prochaine : float;      (* instant de la prochaine decision *)
  mutable courante : int;         (* action appliquee (0 = route directe) *)
}

type agent = {
  q : float array;                (* nb_etats * nb_actions *)
  visites : int array;
  mutable epsilon : float;        (* exploration *)
  mutable apprend : bool;
  memoires : (int, memoire) Hashtbl.t;
  mutable horloge : float;
  mutable nb_decisions : int;
}

let creer_agent () = {
  q = Array.make (nb_etats * nb_actions) 0.;
  visites = Array.make (nb_etats * nb_actions) 0;
  epsilon = 0.;
  apprend = false;
  memoires = Hashtbl.create 64;
  horloge = 0.;
  nb_decisions = 0;
}

let reinitialiser_episode ag =
  Hashtbl.reset ag.memoires;
  ag.horloge <- 0.

let max_q ag s =
  let m = ref neg_infinity in
  for a = 0 to nb_actions - 1 do
    m := max !m ag.q.(s * nb_actions + a)
  done;
  !m

let meilleure_action ag s =
  let best = ref 0 in
  for a = 1 to nb_actions - 1 do
    if ag.q.(s * nb_actions + a) > ag.q.(s * nb_actions + !best) then best := a
  done;
  !best

let choisir_action ag s =
  if ag.apprend && Random.float 1. < ag.epsilon then Random.int nb_actions
  else meilleure_action ag s

let mettre_a_jour ag s a cible =
  let i = s * nb_actions + a in
  ag.visites.(i) <- ag.visites.(i) + 1;
  let alpha = max alpha_min (1. /. float ag.visites.(i)) in
  ag.q.(i) <- ag.q.(i) +. alpha *. (cible -. ag.q.(i))

let memoire ag id =
  match Hashtbl.find_opt ag.memoires id with
  | Some m -> m
  | None ->
      let m = { en_attente = false; s = 0; act = 0; r = 0.; t0 = 0.;
                prochaine = 0.; courante = 0 } in
      Hashtbl.replace ag.memoires id m;
      m

(* ajoute une recompense a la transition en attente de l'avion id *)
let recompenser ag id r =
  match Hashtbl.find_opt ag.memoires id with
  | Some m when m.en_attente -> m.r <- m.r +. r
  | _ -> ()

(* l'avion id quitte le secteur : fin de la transition (etat terminal) *)
let terminer ag id r =
  (match Hashtbl.find_opt ag.memoires id with
   | Some m when m.en_attente && ag.apprend -> mettre_a_jour ag m.s m.act (m.r +. r)
   | _ -> ());
  Hashtbl.remove ag.memoires id

(* evite que la table des memoires grossisse indefiniment (mode simulation) *)
let purger ag avions =
  if Hashtbl.length ag.memoires > 4 * Array.length avions + 16 then begin
    let actifs = Hashtbl.create 64 in
    Array.iter (fun a -> if a.id <> -1 then Hashtbl.replace actifs a.id ()) avions;
    Hashtbl.filter_map_inplace
      (fun id m -> if Hashtbl.mem actifs id then Some m else None) ag.memoires
  end

(*********************************)
(*           decision            *)
(*********************************)

(* A appeler a chaque pas de temps, avant le deplacement.
   Renvoie le nombre de nouvelles manoeuvres. *)
let reagir_agent ag avions dt =
  let n = ref 0 in
  Array.iter (fun a ->
    if a.id <> -1 then
      match conflit_urgent avions a with
      | None ->
          (* pas (ou plus) de conflit : route directe. La transition reste en
             attente : elle sera fermee a la prochaine decision ou a la sortie. *)
          a.evite <- false;
          (match Hashtbl.find_opt ag.memoires a.id with
           | Some m -> m.courante <- 0; m.prochaine <- ag.horloge
           | None -> ())
      | Some c ->
          let m = memoire ag a.id in
          if ag.horloge >= m.prochaine then begin
            let s = encode_etat a c in
            if m.en_attente && ag.apprend then begin
              let k = (ag.horloge -. m.t0) /. periode_decision in
              mettre_a_jour ag m.s m.act (m.r +. (gamma ** k) *. max_q ag s)
            end;
            let act = choisir_action ag s in
            ag.nb_decisions <- ag.nb_decisions + 1;
            if act <> 0 && act <> m.courante then incr n;
            m.en_attente <- true; m.s <- s; m.act <- act; m.r <- 0.;
            m.t0 <- ag.horloge;
            m.prochaine <- ag.horloge +. periode_decision;
            m.courante <- act;
            if act = 0 then a.evite <- false
            else begin
              a.cap_evite <- normalise (cap_vers_cible a +. decalages.(act));
              a.evite <- true
            end
          end;
          if cout_deviation <> 0. && a.evite then
            recompenser ag a.id (cout_deviation *. dt)) avions;
  ag.horloge <- ag.horloge +. dt;
  purger ag avions;
  !n

(*********************************)
(*   sauvegarde / chargement     *)
(*********************************)

let sauvegarder ag fichier =
  let oc = open_out fichier in
  Printf.fprintf oc "%d %d\n" nb_etats nb_actions;
  for s = 0 to nb_etats - 1 do
    for a = 0 to nb_actions - 1 do
      let i = s * nb_actions + a in
      Printf.fprintf oc "%h %d " ag.q.(i) ag.visites.(i)
    done;
    output_char oc '\n'
  done;
  close_out oc

let charger fichier =
  let ag = creer_agent () in
  (try
     let ic = open_in fichier in
     let ib = Scanf.Scanning.from_channel ic in
     Scanf.bscanf ib " %d %d" (fun ne na ->
       if ne <> nb_etats || na <> nb_actions then
         failwith "table Q incompatible avec l'encodage actuel");
     for i = 0 to nb_etats * nb_actions - 1 do
       Scanf.bscanf ib " %h %d" (fun v n -> ag.q.(i) <- v; ag.visites.(i) <- n)
     done;
     close_in ic
   with
   | Sys_error _ ->
       Printf.eprintf "Conflitsrl : %s introuvable, lancer d'abord 'make train' \
                       (sans table, les avions volent direct)\n%!" fichier
   | Failure msg | Scanf.Scan_failure msg ->
       Printf.eprintf "Conflitsrl : lecture de %s impossible (%s)\n%!" fichier msg);
  ag

(* agent utilise par la simulation graphique : politique gloutonne, sans apprentissage *)
let agent_simu = lazy (charger fichier_qtable)

let reagir avions dt = reagir_agent (Lazy.force agent_simu) avions dt
