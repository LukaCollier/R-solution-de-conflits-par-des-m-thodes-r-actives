open Graphics
open Avions
 
(* Compilation : voir le makefile (scenarios.ml doit etre compile avant io.ml) *)
 
(*********)
(* Types *)
(*********)
 
(* scenarios = true : l'utilisateur a choisi le mode scenarios (cas atomiques / pathologiques) *)
type settings = { max_planes : int; radius : float; scenarios : bool }
 
type slider = {
  label : string;
  sl_x : int; sl_y : int; sl_w : int;
  vmin : int; vmax : int;
  mutable value : int;
}
 
(**************)
(* Constantes *)
(**************)
let win_w = 1000
let win_h = 700
let cx = 350                (* centre du secteur, en pixels *)
let cy = 350
let r_px = 320              (* rayon du secteur affiche, en pixels *)
let max_radius = 100        (* rayon max reglable, en NM *)
 
let grey = rgb 215 215 215
 
let open_window () =
  open_graph (Printf.sprintf " %dx%d" win_w win_h);
  set_window_title "Resolution de conflits - methodes reactives";
  auto_synchronize false
 
(************************)
(* Curseurs et bouton   *)
(************************)
 
let slider_px s = s.sl_x + (s.value - s.vmin) * s.sl_w / (s.vmax - s.vmin)
 
let draw_slider s =
  set_color black;
  moveto s.sl_x s.sl_y; lineto (s.sl_x + s.sl_w) s.sl_y;
  moveto s.sl_x (s.sl_y + 25);
  draw_string (Printf.sprintf "%s : %d" s.label s.value);
  set_color blue;
  fill_circle (slider_px s) s.sl_y 8;
  set_color black;
  draw_circle (slider_px s) s.sl_y 8
 
let on_slider s (x, y) =
  abs (y - s.sl_y) <= 14 && s.sl_x - 10 <= x && x <= s.sl_x + s.sl_w + 10
 
let set_slider s x =
  let x = max s.sl_x (min (s.sl_x + s.sl_w) x) in
  let range = s.vmax - s.vmin in
  s.value <- s.vmin + ((x - s.sl_x) * range + s.sl_w / 2) / s.sl_w
 
let btn_x = 700 and btn_y = 200 and btn_w = 250 and btn_h = 50
 
let on_button (x, y) =
  btn_x <= x && x <= btn_x + btn_w && btn_y <= y && y <= btn_y + btn_h
 
let draw_button () =
  set_color green; fill_rect btn_x btn_y btn_w btn_h;
  set_color black; draw_rect btn_x btn_y btn_w btn_h;
  moveto (btn_x + btn_w / 2 - 25) (btn_y + btn_h / 2 - 5);
  draw_string "Lancer"
 
let btn2_x = 700 and btn2_y = 130 and btn2_w = 250 and btn2_h = 50
 
let on_button2 (x, y) =
  btn2_x <= x && x <= btn2_x + btn2_w && btn2_y <= y && y <= btn2_y + btn2_h
 
let draw_button2 () =
  set_color (rgb 150 190 255); fill_rect btn2_x btn2_y btn2_w btn2_h;
  set_color black; draw_rect btn2_x btn2_y btn2_w btn2_h;
  moveto (btn2_x + btn2_w / 2 - 100) (btn2_y + btn2_h / 2 - 5); (* Mode scenarios (cas types) *)
  draw_string "Mode scenarios (cas types)"
 
(*********************)
(* Ecran de reglages *)
(*********************)
 
(* Apercu : uniquement le secteur a la taille choisie *)
let draw_preview (radius : int) (n : int) =
  let pr = r_px * radius / max_radius in
  set_color grey; fill_circle cx cy pr;
  set_color black; draw_circle cx cy pr;
  moveto (cx - 90) (cy + pr + 8);
  draw_string (Printf.sprintf "Secteur : rayon %d NM, %d avions max" radius n)
 
(* Retourne les reglages choisis *)
let settings_screen () : settings =
  let s_n = { label = "Nombre max d'avions"; sl_x = 700; sl_y = 500; sl_w = 250;
              vmin = 1; vmax = 50; value = 10 } in
  let s_r = { label = "Rayon du secteur (NM)"; sl_x = 700; sl_y = 400; sl_w = 250;
              vmin = 10; vmax = max_radius; value = 50 } in
  let dragging : slider option ref = ref None in
  let fin = ref false and scen = ref false in
  let redraw () =
    clear_graph ();
    draw_preview s_r.value s_n.value;
    draw_slider s_n; draw_slider s_r;
    draw_button ();
    draw_button2 ();
    synchronize ()
  in
  redraw ();
  while not !fin do
    let st = wait_next_event [Button_down; Button_up; Mouse_motion] in
    let p = (st.mouse_x, st.mouse_y) in
    if st.button then begin
      match !dragging with
      | Some s -> set_slider s st.mouse_x
      | None ->
        if on_slider s_n p then (dragging := Some s_n; set_slider s_n st.mouse_x)
        else if on_slider s_r p then (dragging := Some s_r; set_slider s_r st.mouse_x)
        else if on_button p then fin := true
        else if on_button2 p then (scen := true; fin := true)
    end else dragging := None;
    redraw ()
  done;
  { max_planes = s_n.value; radius = float s_r.value; scenarios = !scen }
 
(*********************************)
(* Affichage du secteur (vide)   *)
(*********************************)
 
(* Dessine le secteur sans synchroniser : les avions sont dessines par-dessus *)
let draw_sector (s : settings) : unit =
  clear_graph ();
  set_color grey; fill_circle cx cy r_px;
  set_color black; draw_circle cx cy r_px;
  moveto 700 600; draw_string (Printf.sprintf "Rayon du secteur : %.0f NM" s.radius);
  moveto 700 570; draw_string (Printf.sprintf "Avions max : %d" s.max_planes);
  moveto 700 100; draw_string "Touche q : quitter"
 
let display_sector (s : settings) : unit =
  draw_sector s;
  synchronize ()
 
 
 
 
(* true si l'utilisateur a appuye sur 'q' *)
let quit_requested () : bool =
  let q = ref false in
  while key_pressed () do
    if read_key () = 'q' then q := true
  done;
  !q
 
 
(*********************************)
(* Affichage avion               *)
(*********************************)
 
(* NM (repere centre sur le secteur) -> pixels *)
let px_of_nm (s : settings) (v : vec) : int * int =
  let k = float r_px /. s.radius in
  (cx + int_of_float (Float.round (v.x *. k)),
   cy + int_of_float (Float.round (v.y *. k)))
 
(* Un avion : un point rouge, un trait dans le sens du cap, son numero *)
let draw_plane (s : settings) (a : avion) : unit =
  if a.id <> -1 then begin
    let (px, py) = px_of_nm s a.pos in
    set_color red;
    fill_circle px py 3;
    moveto px py;
    lineto (px + int_of_float (12. *. cos a.cap))
           (py + int_of_float (12. *. sin a.cap));
    set_color black;
    moveto (px + 5) (py + 5);
    draw_string (string_of_int a.id)
  end
 
(* Secteur + tous les avions + nombre d'avions presents, puis synchronize *)
let display_traffic (s : settings) (avions : avion array) (nb : int) (t : float) : unit =
  draw_sector s;
  Array.iter (draw_plane s) avions;
  set_color black;
  moveto 700 540;
  draw_string (Printf.sprintf "t = %.0f s   avions presents : %d" t nb);
  synchronize ()
 
(*********************************)
(* Mode scenarios                *)
(*********************************)
 
(* Actions possibles dans le mode scenarios (boutons ou clavier) *)
type action = Next | Prev | Restart | Pause | Toggle_react | Faster | Slower | Quit
 
let sbtn_h = 30
 
(* (texte, action, x, y, largeur) ; le texte depend de l'etat *)
let scenario_buttons (paused : bool) (reactif : bool) =
  [ ("< Precedent (p)", Prev, 700, 340, 140);
    ("Suivant (n) >", Next, 855, 340, 140);
    ("Relancer (r)", Restart, 700, 300, 140);
    ((if paused then "Reprendre (espace)" else "Pause (espace)"), Pause, 855, 300, 140);
    ((if reactif then "Evitement : AVEC (a)" else "Evitement : SANS (a)"), Toggle_react, 700, 260, 295);
    ("Plus lent (-)", Slower, 700, 220, 140);
    ("Plus rapide (+)", Faster, 855, 220, 140);
    ("Quitter (q)", Quit, 700, 180, 295) ]
 
let draw_scenario_buttons paused reactif =
  List.iter (fun (label, _, x, y, w) ->
    set_color (rgb 230 230 230); fill_rect x y w sbtn_h;
    set_color black; draw_rect x y w sbtn_h;
    let (tw, th) = text_size label in
    moveto (x + (w - tw) / 2) (y + (sbtn_h - th) / 2);
    draw_string label) (scenario_buttons paused reactif)
 
let was_down = ref false
 
(* Lit (sans bloquer) un clic sur un bouton ou une touche. None si rien. *)
let poll_action (paused : bool) (reactif : bool) : action option =
  (* Button_down + Poll : renvoie aussi un appui deja passe (clic tres bref) *)
  let st = wait_next_event [Button_down; Poll] in
  let act = ref None in
  if st.button && not !was_down then
    List.iter (fun (_, a, x, y, w) ->
      if x <= st.mouse_x && st.mouse_x <= x + w && y <= st.mouse_y && st.mouse_y <= y + sbtn_h
      then act := Some a) (scenario_buttons paused reactif);
  was_down := st.button;
  while key_pressed () do
    match read_key () with
    | 'n' -> act := Some Next
    | 'p' -> act := Some Prev
    | 'r' -> act := Some Restart
    | ' ' -> act := Some Pause
    | 'a' -> act := Some Toggle_react
    | '+' -> act := Some Faster
    | '-' -> act := Some Slower
    | 'q' -> act := Some Quit
    | _ -> ()
  done;
  !act
 
(* Une image du mode scenarios.
   trails : id -> positions passees (la plus recente en tete)
   infos  : lignes de resultats a afficher dans le panneau *)
let display_scenario (s : settings) (sc : Scenarios.scenario) (idx : int) (total : int)
    (avions : avion array) (trails : (int, vec list) Hashtbl.t)
    (infos : string list) (paused : bool) (reactif : bool) : unit =
  clear_graph ();
  set_color grey; fill_circle cx cy r_px;
  set_color black; draw_circle cx cy r_px;
  (* route directe vers la cible (gris clair) *)
  set_color (rgb 185 185 185);
  Array.iter (fun a ->
    if a.id <> -1 then begin
      let (x, y) = px_of_nm s a.pos and (tx, ty) = px_of_nm s a.target in
      moveto x y; lineto tx ty;
      draw_circle tx ty 4
    end) avions;
  (* trajectoire deja parcourue *)
  set_color (rgb 215 60 60);
  Hashtbl.iter (fun _ pts ->
    match pts with
    | [] -> ()
    | p0 :: rest ->
      let (x, y) = px_of_nm s p0 in
      moveto x y;
      List.iter (fun p -> let (x, y) = px_of_nm s p in lineto x y) rest) trails;
  (* cercle de protection : rayon = separation / 2, deux cercles qui se touchent = 5 NM *)
  let rp = int_of_float (separation /. 2. *. float r_px /. s.radius) in
  set_color blue;
  Array.iter (fun a ->
    if a.id <> -1 then begin
      let (x, y) = px_of_nm s a.pos in draw_circle x y rp
    end) avions;
  Array.iter (draw_plane s) avions;
  (* paires deja sous la separation : trait rouge epais *)
  set_color (rgb 200 0 0);
  set_line_width 3;
  let n = Array.length avions in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let a = avions.(i) and b = avions.(j) in
      if a.id <> -1 && b.id <> -1 && dist a.pos b.pos < separation then begin
        let (x1, y1) = px_of_nm s a.pos and (x2, y2) = px_of_nm s b.pos in
        moveto x1 y1; lineto x2 y2
      end
    done
  done;
  set_line_width 1;
  (* panneau de droite *)
  set_color black;
  moveto 700 675;
  draw_string (Printf.sprintf "Scenario %d / %d  [%s]" (idx + 1) total
    (match sc.Scenarios.famille with Scenarios.Atomique -> "atomique" | Scenarios.Pathologique -> "pathologique"));
  moveto 700 655; draw_string sc.Scenarios.nom;
  List.iteri (fun i l -> moveto 700 (630 - 16 * i); draw_string l) sc.Scenarios.description;
  List.iteri (fun i l -> moveto 700 (520 - 16 * i); draw_string l) infos;
  draw_scenario_buttons paused reactif;
  (* legende *)
  moveto 700 150; draw_string "Cercle bleu : separation / 2 (5 NM entre deux)";
  moveto 700 135; draw_string "Gris : route directe   Rouge : trajet fait";
  synchronize ()