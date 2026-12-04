open Io
let dt = 1.
let steps_per_frame = 5
let lambda = 0.02

let get_methode () =
  if Array.length Sys.argv < 2 then
    failwith "Usage: ./simu <methode> [--avec|--sans]";
  Sys.argv.(1)

let () =
  Random.self_init ();
  open_window ();
  let s = settings_screen () in
  let methode = get_methode () in (*choix de la methode d'evitement ("dogo" ou "magneto")*)
  let t = Traffic.create_traffic s.max_planes s.radius lambda false methode in
  (* ./simu --avec  : active l'evitement pour comparer *)
  (* ./simu --sans  : desactive l'evitement pour comparer *)
  t.Traffic.reactif <-  (Array.mem "--avec" Sys.argv);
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
        t.Traffic.stats.nb_pertes t.Traffic.stats.nb_manoeuvres t.Traffic.stats.nb_failures t.Traffic.stats.nb_reussites t.Traffic.stats.nb_avions_arrives;
    display_traffic s t.Traffic.avions t.Traffic.nb_avions !temps;
    if quit_requested () then fin := true;
    Unix.sleepf 0.03
  done;
  Graphics.close_graph ()
