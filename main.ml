open Io
let dt = 1.
let steps_per_frame = 5
let lambda = 1. /. 20.

let () =
  Random.self_init ();
  open_window ();
  let s = settings_screen () in
  let t = Traffic.create_traffic s.max_planes s.radius lambda in
  (* ./main.exe --sans  : desactive l'evitement pour comparer *)
  t.Traffic.reactif <- not (Array.mem "--sans" Sys.argv);
  let fin = ref false and temps = ref 0. and frame = ref 0 in
  while not !fin do
    for _ = 1 to steps_per_frame do
      Traffic.step_traffic t dt;
      temps := !temps +. dt
    done;
    incr frame;
    if !frame mod 40 = 0 then
      Printf.printf "t=%4.0fs avions=%d conflits_prevus=%d pertes=%d manoeuvres=%d\n%!"
        !temps t.Traffic.nb_avions t.Traffic.nb_conflits
        t.Traffic.nb_pertes t.Traffic.nb_manoeuvres;
    display_traffic s t.Traffic.avions t.Traffic.nb_avions !temps;
    if quit_requested () then fin := true;
    Unix.sleepf 0.03
  done;
  Graphics.close_graph ()
