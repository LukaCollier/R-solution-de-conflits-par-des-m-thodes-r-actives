(*********************************)
(*          vecteur              *)
(*********************************)

type vec = { x : float; y : float }

let pi = 4. *. atan 1.

let ( +| ) a b = { x = a.x +. b.x; y = a.y +. b.y }
let ( -| ) a b = { x = a.x -. b.x; y = a.y -. b.y }
let ( *| ) k a = { x = k *. a.x; y = k *. a.y }
let dot a b = a.x *. b.x +. a.y *. b.y
let norme a = sqrt (dot a a)
let dist a b = norme (a -| b)
let polaire r t = { x = r *. cos t; y = r *. sin t }
let angle a = atan2 a.y a.x

(*********************************)
(*            avion              *)
(*********************************)

(* speed en noeuds, cap en radians, target et pos en NM.
   evite : manoeuvre en cours ; cap_evite : cap vise pendant la manoeuvre *)
type avion = {
  mutable id : int;
  mutable speed : float;
  mutable cap : float;
  mutable target : vec;
  mutable pos : vec;
  mutable evite : bool;
  mutable cap_evite : float;
}

let avion_vide = {
  id = -1; speed = 0.; cap = 0.;
  target = { x = 0.; y = 0. }; pos = { x = 0.; y = 0. };
  evite = false; cap_evite = 0.;
}

let separation = 5.                  (* NM *)
let taux_virage = 3. *. pi /. 180.   (* 3 deg/s *)
let kt = 1. /. 3600.                 (* 1 noeud en NM/s *)
let tolerance_sortie = 1.
let marge_secteur = 2.

let normalise t =
  let u = mod_float (t +. pi) (2. *. pi) in
  (if u < 0. then u +. 2. *. pi else u) -. pi

let generate_avion id speed cap target pos =
  { id; speed; cap; target; pos; evite = false; cap_evite = 0. }

let update_speed avion new_speed = avion.speed <- new_speed

let turn avion dt new_cap =
  let delta = normalise (new_cap -. avion.cap) in
  let delta_max = taux_virage *. dt in
  if delta > delta_max then avion.cap <- normalise (avion.cap +. delta_max)
  else if delta < -.delta_max then avion.cap <- normalise (avion.cap -. delta_max)
  else avion.cap <- new_cap

let advance avion dt =
  let nr = kt *. avion.speed *. dt in
  avion.pos <- avion.pos +| polaire nr avion.cap

(* ---- nouveautes ---- *)

(* vecteur vitesse en NM/s *)
let vitesse a = (kt *. a.speed) *| polaire 1. a.cap

let cap_vers_cible a = angle (a.target -| a.pos)

let cap_voulu a = if a.evite then a.cap_evite else cap_vers_cible a
