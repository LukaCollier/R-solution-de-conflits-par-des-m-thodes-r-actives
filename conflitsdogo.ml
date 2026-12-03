open Avions

let horizon = 600.             (* s : fenetre de prediction *)
let delta_cap = pi /. 6.       (* pas de deviation : 30 deg *)
let marge = 1.1 *. separation  (* distance visee apres evitement *)

let cross a b = a.x *. b.y -. a.y *. b.x
let actif a = a.id <> -1

(* instant (dans [0, h]) et distance du plus proche passage, trajectoires rectilignes *)
let approche a b h =
  let p = a.pos -| b.pos and v = vitesse a -| vitesse b in
  let vv = dot v v in
  let t = if vv < 1e-12 then 0. else max 0. (min h (-. (dot p v) /. vv)) in
  (t, norme (p +| (t *| v)))

let conflit a b h =
  let (t, d) = approche a b h in
  if d < separation then Some (t, d) else None

(* temps d'arrivee de a et de b au point de croisement des trajectoires *)
let temps_croisement a b =
  let da = polaire 1. a.cap and db = polaire 1. b.cap in
  let c = cross da db in
  if abs_float c < 1e-9 then None              (* trajectoires paralleles *)
  else
    let ab = b.pos -| a.pos in
    let s = cross ab db /. c and u = cross ab da /. c in
    if s < 0. || u < 0. then None              (* croisement deja depasse *)
    else Some (s /. (kt *. a.speed), u /. (kt *. b.speed))

(* a est en retard sur b : il arrive apres au croisement (egalite : l'id departage) *)
let en_retard a b =
  match temps_croisement a b with
  | Some (ta, tb) -> if abs_float (ta -. tb) < 1. then a.id > b.id else ta > tb
  | None -> false

(* parmi les conflits ou a est en retard, celui dont le croisement est le plus proche *)
let conflit_prioritaire avions a =
  let best = ref None in
  Array.iter (fun b ->
    if actif b && b.id <> a.id && conflit a b horizon <> None && en_retard a b then
      match temps_croisement a b with
      | Some (ta, _) ->
          (match !best with
           | Some (_, t0) when t0 <= ta -> ()
           | _ -> best := Some (b, ta))
      | None -> ()) avions;
  !best

(* teste 30, 60 puis 90 deg a gauche et a droite ; garde la plus petite
   deviation qui rend la distance minimale >= marge *)
let choisir_cap_evite a b =
  let evalue c = snd (approche { a with cap = c } b horizon) in
  let rec essaie = function
    | [] -> None
    | d :: reste ->
        let g = a.cap +. d and r = a.cap -. d in
        let (c, dist) = if evalue g >= evalue r then (g, evalue g) else (r, evalue r) in
        if dist >= marge then Some c else essaie reste
  in
  let angles = [ delta_cap; 2. *. delta_cap; 3. *. delta_cap ] in
  match essaie angles with
  | Some c -> normalise c
  | None ->
      let d = 3. *. delta_cap in
      normalise (if evalue (a.cap +. d) >= evalue (a.cap -. d) then a.cap +. d else a.cap -. d)

(* methode reactive de base. Renvoie le nombre de nouvelles manoeuvres.
   Un avion en manoeuvre garde son cap d'evitement tant que sa route DIRECTE
   vers la cible est encore en conflit (il est en retard) ; sinon il reprend sa route. *)
let reagir avions =
  let n = ref 0 in
  Array.iter (fun a ->
    if actif a then begin
      let direct = { a with cap = cap_vers_cible a } in
      match conflit_prioritaire avions direct with
      | None -> a.evite <- false
      | Some (b, _) ->
          if not a.evite then begin
            a.cap_evite <- choisir_cap_evite direct b;
            a.evite <- true;
            incr n
          end
    end) avions;
  !n

(* paires deja a moins de 5 NM : conflits non resolus *)
let separation_perdue avions =
  let res = ref [] in
  let n = Array.length avions in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let a = avions.(i) and b = avions.(j) in
      if actif a && actif b && dist a.pos b.pos < separation then
        res := (a, b) :: !res
    done
  done;
  !res

(* nombre de paires en conflit prevu dans l'horizon *)
let conflits_prevus avions =
  let c = ref 0 in
  let n = Array.length avions in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let a = avions.(i) and b = avions.(j) in
      if actif a && actif b && conflit a b horizon <> None then incr c
    done
  done;
  !c
