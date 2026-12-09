(* Scenarios predefinis : cas atomiques (un mecanisme isole) et cas pathologiques
   (situations ou la methode reactive risque d'echouer).
   Les textes n'ont pas d'accents : Graphics.draw_string les gere mal. *)
open Avions

type famille = Atomique | Pathologique

type scenario = {
  nom : string;
  famille : famille;
  rayon : float;                  (* rayon du secteur, en NM *)
  description : string list;      (* lignes courtes (~44 caracteres max) *)
  construit : unit -> avion list; (* avions neufs a chaque lancement : les avions sont mutables *)
}

(*****************)
(* Constructeurs *)
(*****************)

let r = 50.
let deg d = d *. pi /. 180.

(* point du bord du secteur a l'angle d (en degres) *)
let bord d = polaire r (deg d)

let pt x y = { x; y }

(* avion en pos, cap droit vers target *)
let mk id speed pos target =
  generate_avion id speed (angle (target -| pos)) target pos

(* traverse le secteur du bord a_in vers le bord a_out *)
let traversee id speed a_in a_out = mk id speed (bord a_in) (bord a_out)

(* traverse le secteur le long de la corde horizontale d'ordonnee y, de gauche a droite *)
let corde id speed y =
  let x = sqrt (r *. r -. y *. y) in
  mk id speed (pt (-.x) y) (pt x y)

(* n avions regulierement repartis sur le bord, tous vers le point oppose :
   leurs routes passent toutes par le centre *)
let etoile n speed =
  List.init n (fun i ->
    let a = 360. *. float i /. float n in
    traversee i speed a (a +. 180.))

(*************)
(* Scenarios *)
(*************)

let tous : scenario list = [

  (* ---------- atomiques ---------- *)

  { nom = "A0  Temoin : routes paralleles";
    famille = Atomique; rayon = r;
    description = [ "Deux avions sur des routes paralleles,";
                    "a 30 NM l'une de l'autre.";
                    "Aucun conflit : 0 manoeuvre attendue." ];
    construit = (fun () -> [ corde 0 250. 15.; corde 1 250. (-15.) ]) };

  { nom = "A1  Croisement a 90 deg";
    famille = Atomique; rayon = r;
    description = [ "Deux routes perpendiculaires qui se";
                    "croisent au centre. Vitesses 250 et";
                    "230 kt : l'avion 1 arrive apres." ];
    construit = (fun () -> [ traversee 0 250. 180. 0.; traversee 1 230. 270. 90. ]) };

  { nom = "A2  Croisement a 45 deg (angle aigu)";
    famille = Atomique; rayon = r;
    description = [ "Croisement a angle aigu au centre.";
                    "Vitesses 250 et 240 kt." ];
    construit = (fun () -> [ traversee 0 250. 180. 0.; traversee 1 240. 225. 45. ]) };

  { nom = "A3  Arrivee simultanee (egalite)";
    famille = Atomique; rayon = r;
    description = [ "Croisement a 90 deg, meme vitesse, meme";
                    "distance : les deux avions arrivent au";
                    "croisement en meme temps. L'egalite est";
                    "departagee par l'identifiant." ];
    construit = (fun () -> [ traversee 0 250. 180. 0.; traversee 1 250. 270. 90. ]) };

  (* ---------- pathologiques ---------- *)

  { nom = "P1  Face a face exact";
    famille = Pathologique; rayon = r;
    description = [ "Deux avions face a face sur la meme";
                    "route. Les routes sont colineaires :";
                    "pas de point de croisement defini." ];
    construit = (fun () -> [ traversee 0 250. 180. 0.; traversee 1 250. 0. 180. ]) };

  { nom = "P2  Rattrapage (meme route)";
    famille = Pathologique; rayon = r;
    description = [ "Un avion rapide (300 kt) rattrape un";
                    "avion lent (150 kt) sur la meme route";
                    "et vers la meme cible." ];
    construit = (fun () -> [ mk 0 150. (pt (-30.) 0.) (bord 0.);
                             mk 1 300. (bord 180.) (bord 0.) ]) };
  
  { nom = "P3  Convergence de 3 avions";
    famille = Pathologique; rayon = r;
    description = [ "Trois avions a 120 deg, meme vitesse :";
                    "ils arrivent ensemble au centre." ];
    construit = (fun () -> etoile 3 250.) };

  { nom = "P4  Convergence de 6 avions";
    famille = Pathologique; rayon = r;
    description = [ "Six avions a 60 deg, meme vitesse :";
                    "ils arrivent ensemble au centre." ];
    construit = (fun () -> etoile 6 250.) };

  { nom = "P5  Deja sous la separation";
    famille = Pathologique; rayon = r;
    description = [ "Deux avions demarrent a 3 NM l'un de";
                    "l'autre (separation 5 NM) : la perte";
                    "initiale est inevitable et comptee.";
                    "A observer : l'ecart se retablit-il ?" ];
    construit = (fun () -> [ mk 0 250. (pt (-40.) 0.) (bord 0.);
                             mk 1 250. (pt (-40.) 3.) (bord 340.) ]) };

  { nom = "P6  Flux parallele croise";
    famille = Pathologique; rayon = r;
    description = [ "Trois avions en flux parallele (6 NM";
                    "d'ecart), croises par un avion perpen-";
                    "diculaire : devier pousse dans le flux" ;
                    "voisin (effet domino)." ];
    construit = (fun () -> [ corde 0 250. (-6.); corde 1 250. 0.; corde 2 250. 6.;
                             traversee 3 250. 270. 90. ]) };

  { nom = "P7  Croisement pres du bord";
    famille = Pathologique; rayon = r;
    description = [ "Deux avions entrent cote a cote et se";
                    "croisent a 13 NM du bord. Une deviation";
                    "peut les faire sortir du secteur." ];
    construit = (fun () -> [ traversee 0 250. 80. 200.; traversee 1 250. 100. 340. ]) };
  { nom = "P8  Temoin : routes paralleles";
    famille = Pathologique; rayon = r;
    description = [ "Deux avions sur des routes paralleles,";
                    "a 3 NM l'une de l'autre.";
                    "Aucun conflit : 0 manoeuvre attendue." ];
    construit = (fun () -> [ corde 0 250. 1.5; corde 1 250. (-1.5) ]) };
]
