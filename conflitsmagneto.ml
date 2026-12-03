(* Seul un lâche se sent puissant en écrasant des fourmis *)
open Avions

let horizon = 600.             (* s : fenetre de prediction *)
let delta_cap = pi /. 6.       (* pas de deviation : 30 deg *)
let marge = 1.1 *. separation  (* distance visee apres evitement *)

let actif a = a.id <> -1
let rayon_influence = 20.     (* NM : zone d'influence d'un avion (4*sep)*)
let gain = 1.5 (*gain force d'évitement possible de le modifier a signaler dans le rapport*)

let force avions a =
  let vers_cible = a.target -| a.pos in
  let f = ref ((1. /. max 1e-6 (norme vers_cible)) *| vers_cible) in
  let gauche = polaire 1. (a.cap +. pi /. 2.) in   (* perpendiculaire au cap, vers la gauche *)
  Array.iter (fun b ->
    if b.id <> -1 && b.id <> a.id then begin
      let p = a.pos -| b.pos in                 (* de b vers a *)
      let d = norme p in                        (* distance entre a et b *)
      let v = vitesse a -| vitesse b in         (* vitesse de a vue par b *)
      let se_rapprochent = dot p v < 0. in
      if d > 1e-6 && d < rayon_influence && se_rapprochent then begin
        (* 0 au bord de la zone, gain a 5 NM, encore plus si plus pres *)
        let w = gain *. ((rayon_influence -. d) /. (rayon_influence -. separation)) ** 2. in
        (* ou sera a par rapport a b au plus proche passage *)
        let t = min horizon (-. dot p v /. dot v v) in
        let pc = p +| t *| v in                 (*ou sera a par rapport a b au plus proche passage *)
        let s = dot pc gauche in                (* > 0 : a passera a gauche de b *)
        let cote =
          if norme pc < 0.5 || abs_float s < 0.05 *. norme pc then -1.   (* ambigu : a droite *)
          else if s > 0. then 1. else -1. in
        f := !f +| (cote *. w) *| gauche;
      end
    end) avions;
  !f



let reagir avions =
  Array.map_inplace (fun a ->
    begin
      if actif a then 
        let f=force avions a in
        let na ={a with cap_evite =angle f; evite =true} in
        na
      else 
        a
    end 
    ) avions;
  0 (* bougougaga je suis zero*)