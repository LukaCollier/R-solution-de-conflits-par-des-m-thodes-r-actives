open Avions
type stats = {
  mutable nb_manoeuvres : int; mutable nb_pertes : int; mutable nb_conflits : int;
  mutable pertes : (int * int, unit) Hashtbl.t;
  mutable nb_failures : int; mutable nb_reussites : int; mutable nb_avions_arrives : int;
}
type traffic = {
  mutable avions : avion array; max_avions : int; rayon : float; lambda : float;
  mutable nb_avions : int; mutable id_counter : int; mutable reactif : bool;
  mutable stats : stats; methode_evitement : string;
}
let create_traffic max_avions rayon lambda reactif methode = {
  avions = Array.init max_avions (fun _ -> avion_vide);
  max_avions; rayon; lambda; nb_avions = 0; id_counter = 0; reactif;
  stats = { nb_manoeuvres = 0; nb_pertes = 0; nb_conflits = 0; pertes = Hashtbl.create 16;
            nb_failures = 0; nb_reussites = 0; nb_avions_arrives = 0 };
  methode_evitement = methode;
}
let knuth_poisson lambda =
  let l = exp (-.lambda) in
  let rec loop k p = let u = Random.float 1. in let p' = p *. u in if p' <= l then k else loop (k + 1) p' in
  loop 0 1.
let emplacement_libre (t : traffic) =
  let rec aux i = if i >= t.max_avions then None else if t.avions.(i).id = -1 then Some i else aux (i + 1) in aux 0
(* Un avion n'est injecte que s'il n'entre pas en conflit immediat : pas a moins de
   [ecart_entree] NM d'un avion present, et pas de conflit prevu dans les [delai_entree] s.
   Sans cette garde, des avions naissent deja a moins de 5 NM d'un autre (perte
   impossible a eviter par n'importe quel algorithme). On retire au sort jusqu'a
   [essais_entree] fois ; si aucun tirage ne convient, l'arrivee est reportee. *)
let ecart_entree = 12.
let delai_entree = 90.
let essais_entree = 30

let entree_acceptable (t : traffic) cand =
  Array.for_all (fun b ->
    b.id = -1
    || (dist cand.pos b.pos >= ecart_entree
        && Conflits.conflit cand b delai_entree = None)) t.avions

let generate_plane (t : traffic) =
  match emplacement_libre t with
  | None -> ()
  | Some index ->
      let id = t.id_counter in
      let tire () =
        let speed = Random.float 200. +. 100. in
        let angleinit = Random.float (2. *. pi) in
        (* cible a peu pres a l'oppose de l'entree : traversee longue *)
        let anglefinal = angleinit +. pi +. (Random.float pi -. pi /. 2.) in
        let pos = polaire t.rayon angleinit in
        let target = polaire t.rayon anglefinal in
        generate_avion id speed (angle (target -| pos)) target pos
      in
      let rec essaie k =
        if k = 0 then None
        else
          let cand = tire () in
          if entree_acceptable t cand then Some cand else essaie (k - 1)
      in
      (match essaie essais_entree with
       | None -> ()
       | Some a ->
           t.avions.(index) <- a;
           t.nb_avions <- t.nb_avions + 1;
           t.id_counter <- t.id_counter + 1)

let generate_traffic (t : traffic) dt =
  let n = knuth_poisson (t.lambda *. dt) in for _ = 1 to n do generate_plane t done
let a_quitte_secteur (t : traffic) a =
  let flg = norme a.pos >= t.rayon && dot a.pos (polaire 1. a.cap) > 0. in
  if flg && norme (a.pos -| a.target) > 1. then t.stats.nb_failures <- t.stats.nb_failures + 1;
  flg
let maj_stats (t : traffic) =
  let courantes = Hashtbl.create 16 in
  List.iter (fun (a, b) ->
    let k = (min a.id b.id, max a.id b.id) in
    Hashtbl.replace courantes k ();
    if not (Hashtbl.mem t.stats.pertes k) then t.stats.nb_pertes <- t.stats.nb_pertes + 1)
    (Conflits.separation_perdue t.avions);
  t.stats.pertes <- courantes;
  t.stats.nb_conflits <- Conflits.conflits_prevus t.avions;
  t.stats.nb_reussites <- t.stats.nb_avions_arrives - t.stats.nb_failures
let step_traffic (t : traffic) dt =
  if t.reactif then begin
    let n = match t.methode_evitement with
      | "magneto" -> Conflitsmagneto.reagir t.avions
      | _ -> Conflits.reagir t.avions in
    t.stats.nb_manoeuvres <- t.stats.nb_manoeuvres + n
  end else Array.iter (fun a -> a.evite <- false) t.avions;
  Array.iter (fun a -> if a.id <> -1 then begin turn a dt (cap_voulu a); advance a dt end) t.avions;
  Array.iteri (fun i a ->
    if a.id <> -1 && a_quitte_secteur t a then begin
      t.avions.(i) <- avion_vide; t.nb_avions <- t.nb_avions - 1;
      t.stats.nb_avions_arrives <- t.stats.nb_avions_arrives + 1 end) t.avions;
  generate_traffic t dt; maj_stats t

  (* Trafic a partir d'avions predefinis (mode scenarios) :
   lambda = 0, donc plus aucune generation aleatoire *)
let create_scenario (avions : avion list) rayon reactif methode =
  let n = List.length avions in
  let t = create_traffic n rayon 0. reactif methode in
  List.iteri (fun i a -> t.avions.(i) <- a) avions;
  t.nb_avions <- n;
  t.id_counter <- n;
  t
