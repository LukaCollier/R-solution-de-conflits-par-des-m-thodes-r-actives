open Io
let dt = 1.
let steps_per_frame = 5
let lambda = 0.02

(* ---------------------------------------------------------------- *)
(* Mode normal : trafic aleatoire (inchange)                         *)
(* ---------------------------------------------------------------- *)

let run_random (s : settings) methode avec =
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
  done

(* ---------------------------------------------------------------- *)
(* Mode scenarios : cas atomiques et pathologiques                   *)
(* ---------------------------------------------------------------- *)

(* Attend ~30 ms en lisant la souris et le clavier toutes les 5 ms :
   un clic tres bref n'est pas manque entre deux images. *)
let attend_action paused reactif =
  let rec aux k =
    if k = 0 then None
    else match poll_action paused reactif with
      | Some a -> Some a
      | None -> Unix.sleepf 0.005; aux (k - 1)
  in
  aux 6

let run_scenarios methode avec0 =
  let total = List.length Scenarios.tous in
  let idx = ref 0 and reactif = ref avec0 and paused = ref false in
  let spf = ref steps_per_frame and fin = ref false in
  let s = ref { max_planes = 0; radius = 50.; scenarios = true } in
  let t = ref (Traffic.create_traffic 1 50. 0. false methode) in
  let trails : (int, Avions.vec list) Hashtbl.t = Hashtbl.create 16 in
  let temps = ref 0. and mindist = ref infinity in
  (* (re)charge le scenario courant avec des avions neufs *)
  let charge () =
    let sc = List.nth Scenarios.tous !idx in
    let avions = sc.Scenarios.construit () in
    s := { max_planes = List.length avions; radius = sc.Scenarios.rayon; scenarios = true };
    Conflits.rayon_secteur := sc.Scenarios.rayon;
    t := Traffic.create_scenario avions sc.Scenarios.rayon !reactif methode;
    Hashtbl.reset trails;
    temps := 0.; mindist := infinity; paused := false
  in
  let observe () =
    let av = !t.Traffic.avions in
    Array.iter (fun a ->
      if a.Avions.id <> -1 then begin
        let old = try Hashtbl.find trails a.Avions.id with Not_found -> [] in
        Hashtbl.replace trails a.Avions.id (a.Avions.pos :: old)
      end) av;
    let n = Array.length av in
    for i = 0 to n - 1 do
      for j = i + 1 to n - 1 do
        let a = av.(i) and b = av.(j) in
        if a.Avions.id <> -1 && b.Avions.id <> -1 then
          mindist := min !mindist (Avions.dist a.Avions.pos b.Avions.pos)
      done
    done
  in
  let infos () =
    let st = !t.Traffic.stats in
    let fini = !t.Traffic.nb_avions = 0 in
    [ Printf.sprintf "t = %.0f s%s" !temps (if fini then "  (termine)" else "");
      Printf.sprintf "Avions presents : %d" !t.Traffic.nb_avions;
      Printf.sprintf "Evitement : %s (%s)" (if !reactif then "AVEC" else "SANS") methode;
      Printf.sprintf "Manoeuvres : %d" st.Traffic.nb_manoeuvres;
      Printf.sprintf "Pertes de separation : %d" st.Traffic.nb_pertes;
      (if !mindist = infinity then "Distance min : -"
       else Printf.sprintf "Distance min : %.1f NM" !mindist);
      Printf.sprintf "Echecs d'arrivee : %d" st.Traffic.nb_failures;
      (if not fini then ""
       else if st.Traffic.nb_pertes = 0 && st.Traffic.nb_failures = 0
       then "RESULTAT : OK"
       else "RESULTAT : ECHEC") ]
  in
  charge ();
  while not !fin do
    if not !paused && !t.Traffic.nb_avions > 0 then begin
      for _ = 1 to !spf do
        if !t.Traffic.nb_avions > 0 then begin
          Traffic.step_traffic !t dt;
          temps := !temps +. dt;
          observe ()
        end
      done
    end;
    display_scenario !s (List.nth Scenarios.tous !idx) !idx total
      !t.Traffic.avions trails (infos ()) !paused !reactif;
    (match attend_action !paused !reactif with
     | None -> ()
     | Some Quit -> fin := true
     | Some Next -> idx := (!idx + 1) mod total; charge ()
     | Some Prev -> idx := (!idx + total - 1) mod total; charge ()
     | Some Restart -> charge ()
     | Some Pause -> paused := not !paused
     | Some Toggle_react -> reactif := not !reactif; charge ()
     | Some Faster -> spf := min 50 (!spf * 2)
     | Some Slower -> spf := max 1 (!spf / 2))
  done

(* ---------------------------------------------------------------- *)
exception Missing_method
let get_method () =
  try
    match Sys.argv.(1) with
    | "magneto" -> "magneto"
    | "conflits" -> "conflits"
    | _ -> failwith "Usage: ./main [magneto|conflits] [--avec]"
  with 
  | Invalid_argument _ | Sys_error _ | Failure _ -> raise Missing_method
let () =
  Random.self_init ();
  open_window ();
  let s = settings_screen () in
  (* methode : "magneto" si present dans la ligne de commande, sinon "conflits" *)
  let methode = get_method () in
  (* evitement actif seulement avec --avec *)
  let avec = Array.mem "--avec" Sys.argv in
  if s.scenarios then run_scenarios methode avec
  else begin
    Conflits.rayon_secteur := s.radius;
    run_random s methode avec
  end;
  Graphics.close_graph ()