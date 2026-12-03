open Avions

type traffic = {
  mutable avions : avion array;
  max_avions : int;
  rayon : float;
  lambda : float;
  mutable nb_avions : int;
  mutable id_counter : int;
  (* nouveautes *)
  mutable reactif : bool;                         (* evitement actif ou non *)
  mutable nb_manoeuvres : int;
  mutable nb_pertes : int;                        (* pertes de separation distinctes *)
  mutable nb_conflits : int;                      (* conflits prevus a l'instant courant *)
  mutable pertes : (int * int, unit) Hashtbl.t;   (* paires actuellement a < 5 NM *)
}

let create_traffic max_avions rayon lambda = {
  avions = Array.init max_avions (fun _ -> avion_vide);
  max_avions; rayon; lambda;
  nb_avions = 0; id_counter = 0;
  reactif = true; nb_manoeuvres = 0; nb_pertes = 0; nb_conflits = 0;
  pertes = Hashtbl.create 16;
}

let knuth_poisson lambda =
  let l = exp (-.lambda) in
  let rec loop k p =
    let u = Random.float 1. in
    let p' = p *. u in
    if p' <= l then k else loop (k + 1) p'
  in
  loop 0 1.

let emplacement_libre (t : traffic) =
  let rec aux i =
    if i >= t.max_avions then None
    else if t.avions.(i).id = -1 then Some i
    else aux (i + 1)
  in
  aux 0

let generate_plane (t : traffic) =
  match emplacement_libre t with
  | None -> ()
  | Some index ->
      let id = t.id_counter in
      let speed = Random.float 200. +. 100. in
      let angleinit = Random.float (2. *. pi) in
      (* cible a peu pres a l'oppose de l'entree : traversee longue *)
      let anglefinal = angleinit +. pi +. (Random.float pi -. pi /. 2.) in
      let pos = polaire t.rayon angleinit in
      let target = polaire t.rayon anglefinal in
      let cap = angle (target -| pos) in
      t.avions.(index) <- generate_avion id speed cap target pos;
      t.nb_avions <- t.nb_avions + 1;
      t.id_counter <- t.id_counter + 1

let generate_traffic (t : traffic) dt =
  let n = knuth_poisson (t.lambda *. dt) in
  for _ = 1 to n do generate_plane t done

let a_quitte_secteur (t : traffic) a =
  norme a.pos >= t.rayon && dot a.pos (polaire 1. a.cap) > 0.

(* statistiques : pertes de separation (chaque paire comptee une fois par episode) *)
let maj_stats (t : traffic) =
  let courantes = Hashtbl.create 16 in
  List.iter (fun (a, b) ->
    let k = (min a.id b.id, max a.id b.id) in
    Hashtbl.replace courantes k ();
    if not (Hashtbl.mem t.pertes k) then t.nb_pertes <- t.nb_pertes + 1)
    (Conflits.separation_perdue t.avions);
  t.pertes <- courantes;
  t.nb_conflits <- Conflits.conflits_prevus t.avions

let step_traffic (t : traffic) dt =
  (* 1. decision *)
  if t.reactif then
    t.nb_manoeuvres <- t.nb_manoeuvres + Conflits.reagir t.avions
  else
    Array.iter (fun a -> a.evite <- false) t.avions;
  (* 2. virage puis deplacement *)
  Array.iter (fun a ->
    if a.id <> -1 then begin
      turn a dt (cap_voulu a);
      advance a dt
    end) t.avions;
  (* 3. sorties *)
  Array.iteri (fun i a ->
    if a.id <> -1 && a_quitte_secteur t a then begin
      t.avions.(i) <- avion_vide;
      t.nb_avions <- t.nb_avions - 1
    end) t.avions;
  (* 4. nouveaux avions et stats *)
  generate_traffic t dt;
  maj_stats t
