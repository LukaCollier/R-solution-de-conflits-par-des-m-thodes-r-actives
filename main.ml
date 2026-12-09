open Io
let dt = 1.
let steps_per_frame = 5
let lambda = 0.02

let () =
  Random.self_init ();
  open_window ();
  let s = settings_screen () in
  Conflits.rayon_secteur := s.radius;
  (* methode : "magneto" si present dans la ligne de commande, sinon "conflits" *)
  let methode = if Array.mem "magneto" Sys.argv then "magneto" else "conflits" in
  (* evitement actif seulement avec --avec *)
  let avec = Array.mem "--avec" Sys.argv in
  let t = Traffic.create_traffic s.max_planes s.radius lambda avec methode in
  let fin = ref false and temps = ref 0. and frame = ref 0 in
  while not !fin do
    for _ = 1 to steps_per_frame do
      Traffic.step_traffic t dt;
      temps := !temps +. dt
    done;
    incr frame;
    if !frame mod 40 = 0 then
      Printf.printf "t=%4.0fs avions=%d conflits_prevus=%d pertes=%d manoeuvres=%d echec d'arrivee=%d reussites=%d total avions=%d\n%!"
        !temps t.Traffic.nb_avions t.Traffic.stats.nb_conflits
        t.Traffic.stats.nb_pertes t.Traffic.stats.nb_manoeuvres
        t.Traffic.stats.nb_failures t.Traffic.stats.nb_reussites
        t.Traffic.stats.nb_avions_arrives;
    display_traffic s t.Traffic.avions t.Traffic.nb_avions !temps;
    if quit_requested () then fin := true;
    Unix.sleepf 0.03
  done;
  Graphics.close_graph ()
