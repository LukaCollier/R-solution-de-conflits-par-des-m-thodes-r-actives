open Avions

(* ================================================================== *)
(*  Methode reactive pour DEUX avions (ou plus), quel que soit le       *)
(*  secteur : chaque avion simule ses virages (3 deg/s) avant de        *)
(*  choisir son cap, et ne dévie que du minimum necessaire.             *)
(* ================================================================== *)

(* ---------- parametres ---------- *)

let horizon = 600.                    (* s : fenetre de prediction maximale *)
let pas = 1.                          (* s : DOIT etre egal au dt de main.ml *)
let rayon_secteur = ref infinity      (* NM : a regler avec  Conflits.rayon_secteur := rayon *)
let marge = 1.1 *. separation         (* distance visee apres evitement (5,5 NM) *)
let seuil_declenche = 1.06 *. separation  (* on ne devie que si la route directe passe a < 5,3 NM *)
let tolerance_aggravation = 0.05      (* NM : pour une paire deja en perte, ne pas se rapprocher *)
let distance_derriere = 6.5           (* NM : on vise un point 6,5 NM derriere l'autre avion *)
let delai_recuperation = 90.          (* s : une paire deja en perte doit etre separee en moins de 90 s *)

(* deviations testees par rapport a la route directe, de la plus petite a la plus grande *)
let deviations =
  List.map (fun d -> d *. pi /. 180.)
    [ 5.; 10.; 15.; 20.; 30.; 40.; 50.; 60.; 75.; 90.; 120.; 150.; 180. ]

let cross a b = a.x *. b.y -. a.y *. b.x
let actif a = a.id <> -1

(* ---------- detection (trajectoires rectilignes) ---------- *)

(* instant (dans [0, h]) et distance du plus proche passage *)
let approche a b h =
  let p = a.pos -| b.pos and v = vitesse a -| vitesse b in
  let vv = dot v v in
  let t = if vv < 1e-12 then 0. else max 0. (min h (-. (dot p v) /. vv)) in
  (t, norme (p +| (t *| v)))

let conflit a b h =
  let (t, d) = approche a b h in
  if d < separation then Some (t, d) else None

(* temps d'arrivee de a et de b au point de croisement de leurs trajectoires *)
let temps_croisement a b =
  let da = polaire 1. a.cap and db = polaire 1. b.cap in
  let c = cross da db in
  if abs_float c < 1e-9 then None              (* trajectoires paralleles *)
  else
    let ab = b.pos -| a.pos in
    let s = cross ab db /. c and u = cross ab da /. c in
    if s < 0. || u < 0. then None              (* croisement deja depasse *)
    else Some (s /. (kt *. a.speed), u /. (kt *. b.speed))

(* ---------- simulation d'un cap d'evitement ---------- *)

(* instant (>= 0) ou un point p de vitesse v sort du secteur *)
let temps_sortie p v =
  let r = !rayon_secteur in
  let vv = dot v v in
  if r = infinity || vv < 1e-12 then infinity
  else
    let pv = dot p v in
    let disc = pv *. pv -. vv *. (dot p p -. r *. r) in
    if disc < 0. then infinity else max 0. ((-. pv +. sqrt disc) /. vv)

let hors_secteur p = norme p > !rayon_secteur +. 1e-6

(* meme loi de virage que Avions.turn *)
let virage_pas h c =
  let delta = normalise (c -. h) in
  let dm = taux_virage *. pas in
  if delta > dm then normalise (h +. dm)
  else if delta < -. dm then normalise (h -. dm)
  else c

(* a vire vers le cap c a 3 deg/s puis va tout droit ; b va tout droit.
   Renvoie (distance minimale, distance a la fin de la fenetre).
   Phase de virage : pas a pas, exactement comme le simulateur.
   Phase rectiligne : formule exacte. La fenetre s'arrete quand un avion sort du secteur. *)
let sim_paire ?(fenetre = horizon) a b c =
  let va_n = kt *. a.speed and vb = vitesse b in
  let ha = ref a.cap and pa = ref a.pos and pb = ref b.pos in
  let dmin = ref (dist !pa !pb) in
  let t = ref 0. and fini = ref false in
  while not !fini && !t < fenetre && abs_float (normalise (c -. !ha)) > 1e-12 do
    ha := virage_pas !ha c;
    pa := !pa +| polaire (va_n *. pas) !ha;
    pb := !pb +| (pas *| vb);
    t := !t +. pas;
    let d = dist !pa !pb in
    if d < !dmin then dmin := d;
    if hors_secteur !pa || hors_secteur !pb then fini := true
  done;
  if !fini || !t >= fenetre then (!dmin, dist !pa !pb)
  else begin
    let va = polaire va_n !ha in
    let p = !pa -| !pb and v = va -| vb in
    let w = min (fenetre -. !t) (min (temps_sortie !pa va) (temps_sortie !pb vb)) in
    let vv = dot v v in
    let tc = if vv < 1e-12 then 0. else max 0. (min w (-. (dot p v) /. vv)) in
    (min !dmin (norme (p +| (tc *| v))), norme (p +| (w *| v)))
  end

(* (acceptable, score) du cap c pour a face a b.
   - paire deja trop proche (d0 < 5 NM, ou d0 < seuil en mode normal) : ne pas empirer
     ET etre separee (>= seuil) en moins de 90 s ;
   - sinon : la distance minimale doit rester >= seuil.
   Mode [indulgent] (dernier recours) : une paire entre 5 NM et le seuil est acceptee
   tant que la distance reste >= 5,05 NM. *)
let evalue_paire ?(indulgent = false) a b c seuil =
  let d0 = dist a.pos b.pos in
  if d0 < separation || (d0 < seuil && not indulgent) then begin
    let (dmin, dfin) = sim_paire ~fenetre:delai_recuperation a b c in
    (dmin >= d0 -. tolerance_aggravation && dfin >= seuil,
     min dmin d0 +. 0.001 *. dfin)
  end else begin
    let requis = if d0 >= seuil then seuil else min d0 (separation +. 0.05) in
    let (dmin, _) = sim_paire a b c in
    (dmin >= requis, dmin)
  end

let evalue_cap ?(indulgent = false) a autres c seuil =
  List.fold_left (fun (ok, sc) b ->
    let (o, s) = evalue_paire ~indulgent a b c seuil in
    (ok && o, min sc s)) (true, infinity) autres

(* ---------- choix du cap ---------- *)

type decision =
  | Libre                    (* la route directe convient *)
  | Cap of float * bool      (* cap d'evitement, et "il est sur" *)

(* ---------- courbe du chien ---------- *)

(* point situe derriere b, sur sa route, a [distance_derriere] NM : il avance avec b *)
let point_derriere b = b.pos -| (distance_derriere *| polaire 1. b.cap)

(* cap de poursuite : a vise ce point a chaque instant ; le virage reste limite a 3 deg/s,
   ce qui donne la courbe du chien *)
let cap_poursuite a b = angle (point_derriere b -| a.pos)

(* compteurs (pour les tests) *)
let nb_poursuite = ref 0
let nb_secours = ref 0

(* Cherche le cap d'evitement.
   1. PRINCIPE : a (en retard) poursuit un point derriere b (courbe du chien),
      s'il garde au moins [marge] NM avec tous les [autres] ;
   2. SECOURS (face a face, depassement, conflit trop proche : "derriere" n'a alors pas de
      sens) : plus petite deviation en angle, de chaque cote, avec deux niveaux d'exigence. *)
let chercher ?poursuite a autres =
  let direct = cap_vers_cible a in
  let seuil0 = if a.evite then marge else seuil_declenche in
  let (ok0, s0) = evalue_cap a autres direct seuil0 in
  if ok0 then Libre
  else begin
    let essai_poursuite =
      match poursuite with
      | None -> None
      | Some b ->
          let c = cap_poursuite a b in
          let (ok, _) = evalue_cap a autres c marge in
          if ok then Some (normalise c) else None
    in
    match essai_poursuite with
    | Some c -> incr nb_poursuite; Cap (c, true)
    | None ->
        incr nb_secours;
        let pref =
          if a.evite then (if normalise (a.cap_evite -. direct) >= 0. then 1. else -1.)
          else -1. in
        let tol = if a.evite then 3. else 0.5 in
        let passe indulgent =
          let meilleur = ref (s0, direct) in
          let rec essaie = function
            | [] -> Cap (normalise (snd !meilleur), false)
            | d :: reste ->
                let cp = direct +. pref *. d and co = direct -. pref *. d in
                let (okp, sp) = evalue_cap ~indulgent a autres cp marge in
                let (oko, so) = evalue_cap ~indulgent a autres co marge in
                if sp > fst !meilleur then meilleur := (sp, cp);
                if so > fst !meilleur then meilleur := (so, co);
                if okp && ((not oko) || sp >= so -. tol) then Cap (normalise cp, true)
                else if oko then Cap (normalise co, true)
                else essaie reste
          in
          essaie deviations
        in
        (match passe false with
         | Cap (_, false) -> passe true
         | r -> r)
  end

(* ---------- qui doit manoeuvrer ? ---------- *)

let sur_route_directe a = { a with cap = cap_vers_cible a }

(* a doit s'ecarter de b : celui qui arrive en retard au croisement.
   Sans croisement (paralleles, deja depasse) : celui qui rattrape l'autre ;
   face a face ou egalite : l'id departage. Un seul des deux est designe. *)
let doit a b =
  match temps_croisement a b with
  | Some (ta, tb) -> if abs_float (ta -. tb) < 1. then a.id > b.id else ta > tb
  | None ->
      let ab = b.pos -| a.pos in
      let a_vise_b = dot (polaire 1. a.cap) ab > 0. in
      let b_vise_a = dot (polaire 1. b.cap) ab < 0. in
      (match a_vise_b, b_vise_a with
       | true, false -> true
       | false, true -> false
       | _ -> a.id > b.id)

(* a est responsable de la paire (a,b) quand c'est a lui de s'ecarter.
   Regle STABLE : un avion deja en manoeuvre le reste (sinon la designation change
   quand il devie et les deux avions s'ecartent chacun leur tour). Sinon : le designe.
   Dans tous les cas, si le designe n'a pas de solution sure tout seul, l'autre l'aide. *)
let responsable a b =
  let designe =
    if a.evite && not b.evite then true
    else if b.evite && not a.evite then false
    else doit (sur_route_directe a) (sur_route_directe b)
  in
  designe
  || (match chercher b [ a ] with Cap (_, false) -> true | _ -> false)

(* ---------- methode reactive ---------- *)

(* Renvoie le nombre de nouvelles manoeuvres. A chaque pas, chaque avion :
   1. ignore les avions dont c'est a l'autre de s'ecarter ;
   2. verifie que sa route directe reste a >= 5,3 NM de tous les autres (virages simules) ;
   3. sinon, s'il est EN RETARD sur un avion b, il le contourne par l'arriere :
      il poursuit un point derriere b (courbe du chien) ;
   4. reprend sa route directe des qu'elle est de nouveau sure. *)
let reagir avions =
  let n = ref 0 in
  Array.iter (fun a ->
    if actif a then begin
      let direct = cap_vers_cible a in
      let seuil = if a.evite then marge else seuil_declenche in
      let a_dir = sur_route_directe a in
      let urgent = ref None in
      let autres =
        Array.fold_left (fun acc b ->
          if actif b && b.id <> a.id then begin
            let (ok, _) = evalue_paire a b direct seuil in
            if ok then b :: acc
            else if responsable a b then begin
              let (t, _) = approche a_dir b horizon in
              (match !urgent with
               | Some (_, t0) when t0 <= t -> ()
               | _ -> urgent := Some (b, t));
              b :: acc
            end else acc
          end else acc) [] avions
      in
      let poursuite = match !urgent with Some (b, _) -> Some b | None -> None in
      match chercher ?poursuite a autres with
      | Libre -> a.evite <- false
      | Cap (c, _) ->
          if not a.evite then incr n;
          a.cap_evite <- c;
          a.evite <- true
    end) avions;
  !n

(* ---------- statistiques ---------- *)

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