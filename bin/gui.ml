open Graphics
open Game_types

type rect = {
  rx : int;
  ry : int;
  rw : int;
  rh : int;
}

type panel_view =
  | No_view
  | Enemy_view
  | Sell_view of position
  | Build_view of Tower.kind
  | Tower_view of position
  | Upgrade_view of position

let window_width = 1240
let window_height = 780
let board_left = 34
let board_bottom = 116
let board_width = 780
let board_height = 580
let panel_left = 842
let panel_width = 362
let viewport_scale = ref 1.0
let viewport_x = ref 0
let viewport_y = ref 0

let scaled_coordinate offset value =
  offset + int_of_float (float_of_int value *. !viewport_scale)

let scaled_length value =
  max 1 (int_of_float (float_of_int value *. !viewport_scale))

let update_viewport () =
  let width = max 1 (size_x ()) and height = max 1 (size_y ()) in
  let scale =
    min
      (float_of_int width /. float_of_int window_width)
      (float_of_int height /. float_of_int window_height)
  in
  viewport_scale := scale;
  viewport_x := (width - scaled_length window_width) / 2;
  viewport_y := (height - scaled_length window_height) / 2

let logical_mouse_position x y =
  ( int_of_float (float_of_int (x - !viewport_x) /. !viewport_scale),
    int_of_float (float_of_int (y - !viewport_y) /. !viewport_scale) )

let fill_rect x y width height =
  Graphics.fill_rect
    (scaled_coordinate !viewport_x x)
    (scaled_coordinate !viewport_y y)
    (scaled_length width) (scaled_length height)

let draw_rect x y width height =
  Graphics.draw_rect
    (scaled_coordinate !viewport_x x)
    (scaled_coordinate !viewport_y y)
    (scaled_length width) (scaled_length height)

let moveto x y =
  Graphics.moveto (scaled_coordinate !viewport_x x)
    (scaled_coordinate !viewport_y y)

let lineto x y =
  Graphics.lineto (scaled_coordinate !viewport_x x)
    (scaled_coordinate !viewport_y y)

let fill_circle x y radius =
  Graphics.fill_circle (scaled_coordinate !viewport_x x)
    (scaled_coordinate !viewport_y y) (scaled_length radius)

let draw_circle x y radius =
  Graphics.draw_circle (scaled_coordinate !viewport_x x)
    (scaled_coordinate !viewport_y y) (scaled_length radius)

let fill_poly points =
  Graphics.fill_poly
    (Array.map
       (fun (x, y) ->
         (scaled_coordinate !viewport_x x, scaled_coordinate !viewport_y y))
       points)

let set_line_width width = Graphics.set_line_width (scaled_length width)

let text_size text =
  let width, height = Graphics.text_size text in
  ( int_of_float (float_of_int width /. !viewport_scale),
    int_of_float (float_of_int height /. !viewport_scale) )

let clear_canvas color =
  set_color color;
  Graphics.fill_rect 0 0 (size_x ()) (size_y ())

let bg = rgb 13 22 35
let panel_bg = rgb 24 36 52
let card_bg = rgb 33 49 68
let card_alt = rgb 41 61 83
let white = rgb 239 243 247
let soft = rgb 170 184 201
let dim = rgb 114 132 153
let teal = rgb 88 220 209
let blue = rgb 111 163 255
let gold = rgb 247 199 90
let red = rgb 232 101 104
let orange = rgb 240 137 73
let purple = rgb 198 136 255
let green = rgb 109 196 120
let disabled = rgb 73 86 104
let outline = rgb 64 86 112
let road = rgb 126 136 153
let road_dark = rgb 98 108 126
let grass1 = rgb 38 87 86
let grass2 = rgb 43 96 95
let blocked1 = rgb 30 55 61
let blocked2 = rgb 27 49 55

let build_rows =
  [
    (Tower.Cannon, { rx = 860; ry = 552; rw = 100; rh = 46 });
    (Tower.Sniper, { rx = 968; ry = 552; rw = 100; rh = 46 });
    (Tower.Rapid, { rx = 1076; ry = 552; rw = 108; rh = 46 });
    (Tower.Mortar, { rx = 860; ry = 500; rw = 158; rh = 46 });
    (Tower.Tesla, { rx = 1026; ry = 500; rw = 158; rh = 46 });
  ]

let context_rect = { rx = 860; ry = 214; rw = 324; rh = 274 }
let enemy_rect = { rx = 860; ry = 214; rw = 324; rh = 410 }
let enemy_close = { rx = 1146; ry = 586; rw = 28; rh = 28 }
let auto_button = { rx = 860; ry = 160; rw = 324; rh = 40 }
let restart_button = { rx = 860; ry = 112; rw = 324; rh = 40 }
let help_button = { rx = 860; ry = 64; rw = 158; rh = 40 }
let enemy_button = { rx = 1026; ry = 64; rw = 158; rh = 40 }
let menu_button = { rx = 860; ry = 16; rw = 158; rh = 40 }
let quit_button = { rx = 1026; ry = 16; rw = 158; rh = 40 }
let card_upgrade_button = { rx = 870; ry = 224; rw = 96; rh = 34 }
let card_target_button = { rx = 974; ry = 224; rw = 96; rh = 34 }
let card_sell_button = { rx = 1078; ry = 224; rw = 96; rh = 34 }
let card_close_button = { rx = 1146; ry = 450; rw = 28; rh = 28 }
let card_confirm_button = { rx = 870; ry = 224; rw = 148; rh = 34 }
let card_cancel_button = { rx = 1026; ry = 224; rw = 148; rh = 34 }
let end_overlay = { rx = 218; ry = 314; rw = 420; rh = 180 }
let endless_button = { rx = 240; ry = 330; rw = 182; rh = 42 }

(** [end_menu_button won] centers the menu button alone or beside Endless Mode.
*)
let end_menu_button won =
  { rx = (if won then 434 else 337); ry = 330; rw = 182; rh = 42 }

type screen_overlay =
  | Normal
  | Help_page
  | Leave_prompt
  | Restart_prompt
  | Quit_prompt
  | Endless_prompt

let help_close = { rx = 1090; ry = 650; rw = 68; rh = 42 }
let dialog_confirm = { rx = 426; ry = 245; rw = 188; rh = 48 }
let dialog_cancel = { rx = 626; ry = 245; rw = 188; rh = 48 }

(** [fill_box color rect] paints a filled rectangle. *)
let fill_box color rect =
  set_color color;
  fill_rect rect.rx rect.ry rect.rw rect.rh

(** [outline_box color rect] draws a rectangle border. *)
let outline_box color rect =
  set_color color;
  draw_rect rect.rx rect.ry rect.rw rect.rh

(** [write color x y text] draws a label. *)
let write color x y text =
  set_color color;
  moveto x y;
  draw_string text

(** [fit_text width label] shortens a label only if its measured pixel width
    exceeds the available space. *)
let fit_text width label =
  let fits value = fst (text_size value) <= width in
  if fits label then label
  else if not (fits "...") then ""
  else
    let rec shorten count =
      let candidate = String.sub label 0 count ^ "..." in
      if fits candidate then candidate else shorten (count - 1)
    in
    shorten (String.length label)

(** [write_fitted color x y width label] draws a label within [width] pixels. *)
let write_fitted color x y width label = write color x y (fit_text width label)

(** [center_text color rect text] centers a fitted label within [rect]. *)
let center_text color rect text =
  let text = fit_text (max 0 (rect.rw - 8)) text in
  let tw, th = text_size text in
  write color
    (rect.rx + ((rect.rw - tw) / 2))
    (rect.ry + ((rect.rh - th) / 2) - 2)
    text

(** [contains rect x y] holds if the screen point lies in [rect]. *)
let contains rect x y =
  x >= rect.rx && x < rect.rx + rect.rw && y >= rect.ry && y < rect.ry + rect.rh

(** [cell_size map] chooses a tile size that fits the board frame. *)
let cell_size map =
  max 1
    (min 72 (min (board_width / Map.width map) (board_height / Map.height map)))

(** [board_rect map] returns the exact rendered board rectangle. *)
let board_rect map =
  let size = cell_size map in
  let width = size * Map.width map and height = size * Map.height map in
  {
    rx = board_left + ((board_width - width) / 2);
    ry = board_bottom + ((board_height - height) / 2);
    rw = width;
    rh = height;
  }

(** [cell_rect map p] converts map coordinates to screen coordinates. *)
let cell_rect map (p : position) =
  let size = cell_size map in
  let board = board_rect map in
  let x = board.rx + (p.x * size) in
  let y = board.ry + board.rh - ((p.y + 1) * size) in
  (x, y, size)

(** [cell_center map p] is the screen-space center of [p]. *)
let cell_center map (p : position) =
  let x, y, size = cell_rect map p in
  (x + (size / 2), y + (size / 2))

(** [mouse_tile map x y] converts a click to a map tile. *)
let mouse_tile map x y =
  let board = board_rect map in
  if not (contains board x y) then None
  else
    let size = cell_size map in
    let px = (x - board.rx) / size in
    let py = Map.height map - 1 - ((y - board.ry) / size) in
    let p : position = { x = px; y = py } in
    if Map.in_bounds map p then Some p else None

(** [tower_color kind] is the accent color used for [kind]. *)
let tower_color = function
  | Tower.Cannon -> teal
  | Tower.Sniper -> blue
  | Tower.Rapid -> gold
  | Tower.Mortar -> orange
  | Tower.Tesla -> purple

(** [enemy_color kind] is the accent color for enemy rendering. *)
let enemy_color = function
  | Enemy.Grunt -> red
  | Enemy.Runner -> gold
  | Enemy.Tank -> blue
  | Enemy.Shield -> rgb 193 223 232
  | Enemy.Titan -> purple

(** [button color border text_color rect label] draws a control button. *)
let button ?(fill_color = card_alt) ?(border = outline) ?(text_color = white)
    rect label =
  fill_box fill_color rect;
  outline_box border rect;
  center_text text_color rect label

(** [draw_title ()] paints the application header. *)
let draw_title () =
  fill_box panel_bg { rx = 20; ry = 728; rw = 1200; rh = 34 };
  write white 36 741 "Tower Defense";
  ()

(** [draw_board_frame map] paints the board container. *)
let draw_board_frame map =
  let frame = board_rect map in
  fill_box panel_bg
    {
      rx = frame.rx - 14;
      ry = frame.ry - 14;
      rw = frame.rw + 28;
      rh = frame.rh + 28;
    };
  fill_box card_bg frame;
  outline_box outline frame

(** [draw_path_overlay map route] draws a clear line showing the route enemies
    currently follow. *)
let draw_path_overlay map route =
  match route with
  | [] | [ _ ] -> ()
  | first :: rest ->
      let x0, y0 = cell_center map first in
      set_color teal;
      fill_circle x0 y0 4;
      let rec loop previous = function
        | [] -> ()
        | p :: tail ->
            let ax, ay = cell_center map previous in
            let bx, by = cell_center map p in
            set_line_width 4;
            moveto ax ay;
            lineto bx by;
            set_line_width 1;
            fill_circle bx by 4;
            loop p tail
      in
      loop first rest

(** [draw_route_arrows map route] adds directional arrow heads to the route. *)
let draw_route_arrows map route =
  let pairs =
    let rec collect acc = function
      | a :: (b :: _ as rest) -> collect ((a, b) :: acc) rest
      | _ -> List.rev acc
    in
    collect [] route
  in
  List.iter
    (fun (a, b) ->
      let ax, ay = cell_center map a in
      let bx, by = cell_center map b in
      let mx = (ax + bx) / 2 and my = (ay + by) / 2 in
      set_color white;
      if bx > ax then
        fill_poly [| (mx - 4, my - 4); (mx - 4, my + 4); (mx + 5, my) |]
      else if bx < ax then
        fill_poly [| (mx + 4, my - 4); (mx + 4, my + 4); (mx - 5, my) |]
      else if by > ay then
        fill_poly [| (mx - 4, my - 4); (mx + 4, my - 4); (mx, my + 5) |]
      else fill_poly [| (mx - 4, my + 4); (mx + 4, my + 4); (mx, my - 5) |])
    pairs

(** [draw_endpoint rect color label] draws an outlined endpoint with its full
    label, even when the map tile is narrower than the text. *)
let draw_endpoint rect color label =
  fill_box panel_bg rect;
  outline_box color rect;
  let tw, th = text_size label in
  let x = rect.rx + ((rect.rw - tw) / 2) in
  let y = rect.ry + ((rect.rh - th) / 2) - 2 in
  fill_box panel_bg { rx = x - 2; ry = y; rw = tw + 4; rh = th };
  write white x y label

(** [draw_grid game hover selected] renders terrain, the route, and selection.
*)
let draw_grid game hover selected =
  let map = Game.map game in
  let route = Game.path game in
  draw_board_frame map;
  for y = 0 to Map.height map - 1 do
    for x = 0 to Map.width map - 1 do
      let p : position = { x; y } in
      let left, bottom, size = cell_rect map p in
      let base_color =
        match Map.get_tile map p with
        | Some Empty -> if (x + y) mod 2 = 0 then blocked1 else blocked2
        | Some Buildable -> if (x + y) mod 2 = 0 then grass1 else grass2
        | Some Path ->
            if List.exists (equal_position p) route then road else road_dark
        | Some Start -> rgb 54 146 122
        | Some Base -> rgb 150 70 84
        | None -> bg
      in
      fill_box base_color
        { rx = left + 1; ry = bottom + 1; rw = size - 2; rh = size - 2 };
      set_color (rgb 44 66 86);
      draw_rect left bottom size size;
      (match Map.get_tile map p with
      | Some Start ->
          outline_box teal
            { rx = left + 4; ry = bottom + 4; rw = size - 8; rh = size - 8 };
          ()
      | Some Base ->
          outline_box red
            { rx = left + 4; ry = bottom + 4; rw = size - 8; rh = size - 8 };
          ()
      | Some Buildable when not (List.exists (equal_position p) route) ->
          set_color (rgb 93 159 151);
          moveto (left + (size / 2) - 5) (bottom + (size / 2));
          lineto (left + (size / 2) + 5) (bottom + (size / 2));
          moveto (left + (size / 2)) (bottom + (size / 2) - 5);
          lineto (left + (size / 2)) (bottom + (size / 2) + 5)
      | Some Path ->
          set_color (rgb 180 193 208);
          fill_circle (left + (size / 2)) (bottom + (size / 2)) 2
      | _ -> ());
      if hover = Some p then
        outline_box white
          { rx = left + 2; ry = bottom + 2; rw = size - 4; rh = size - 4 };
      if selected = Some p then
        outline_box gold
          { rx = left + 2; ry = bottom + 2; rw = size - 4; rh = size - 4 }
    done
  done;
  draw_path_overlay map (Game.path game);
  draw_route_arrows map (Game.path game);
  List.iter
    (fun (p, label, color) ->
      let x, y, size = cell_rect map p in
      let label_rect =
        { rx = x + 2; ry = y + 2; rw = size - 4; rh = size - 4 }
      in
      draw_endpoint label_rect color label)
    [
      (Map.start_position map, "Spawn", teal);
      (Map.base_position map, "Base", red);
    ]

(** [draw_range map position radius color] draws a range preview. *)
let draw_range map (position : position) radius color =
  let cx, cy = cell_center map position in
  let pixel_radius = radius *. float_of_int (cell_size map) in
  let board = board_rect map in
  let point i =
    let angle = 2.0 *. Float.pi *. float_of_int i /. 96.0 in
    ( cx + int_of_float (pixel_radius *. cos angle),
      cy + int_of_float (pixel_radius *. sin angle) )
  in
  set_color color;
  for i = 0 to 95 do
    let x1, y1 = point i and x2, y2 = point (i + 1) in
    if contains board x1 y1 && contains board x2 y2 then (
      moveto x1 y1;
      lineto x2 y2)
  done

(** [draw_tower_icon map tower] paints the tower sprite and level indicator. *)
let draw_tower_icon map tower =
  let left, bottom, size = cell_rect map tower.Tower.position in
  let x = left + (size / 2) and y = bottom + (size / 2) in
  let color = tower_color tower.Tower.kind in
  let radius = max 6 (size / 5) in
  set_color (rgb 20 29 42);
  fill_circle x y (radius + 5);
  set_color (rgb 59 79 101);
  fill_circle x y (radius + 2);
  set_color color;
  (match tower.Tower.kind with
  | Tower.Cannon -> fill_circle x y radius
  | Tower.Sniper ->
      fill_poly
        [| (x, y + radius); (x - radius, y); (x, y - radius); (x + radius, y) |]
  | Tower.Rapid ->
      fill_circle (x - 4) y (max 2 (radius / 2));
      fill_circle (x + 4) y (max 2 (radius / 2))
  | Tower.Mortar ->
      fill_circle x y ((radius / 2) + 3);
      set_color bg;
      fill_circle x y (max 2 (radius / 3))
  | Tower.Tesla ->
      draw_circle x y ((radius / 2) + 3);
      fill_circle x y 4);
  let badge = { rx = x - 11; ry = y - radius - 15; rw = 22; rh = 14 } in
  fill_box panel_bg badge;
  outline_box color badge;
  center_text white badge (string_of_int tower.Tower.level)

(** [draw_enemy_icon game previous fraction enemy] draws an enemy with
    interpolated movement and a health bar. *)
let draw_enemy_icon game previous fraction enemy =
  let map = Game.map game in
  let current_x, current_y = cell_center map (Game.enemy_position game enemy) in
  let x, y =
    match
      List.find_opt
        (fun old -> old.Enemy.id = enemy.Enemy.id)
        (Game.enemies previous)
    with
    | None -> (current_x, current_y)
    | Some old -> (
        (* A Runner can advance two tiles in one tick. Interpolate along each
           route segment, rather than cutting diagonally across corners. *)
        let steps = enemy.Enemy.path_index - old.Enemy.path_index in
        if steps <= 0 || old.Enemy.route <> enemy.Enemy.route then
          (current_x, current_y)
        else
          let progress = max 0.0 (min 1.0 fraction) *. float_of_int steps in
          let segment = min (steps - 1) (int_of_float progress) in
          let local_fraction = progress -. float_of_int segment in
          let index = old.Enemy.path_index + segment in
          match
            ( List.nth_opt enemy.Enemy.route index,
              List.nth_opt enemy.Enemy.route (index + 1) )
          with
          | Some a, Some b ->
              let ax, ay = cell_center map a in
              let bx, by = cell_center map b in
              let lerp first last =
                int_of_float
                  (float_of_int first
                  +. (local_fraction *. float_of_int (last - first)))
              in
              (lerp ax bx, lerp ay by)
          | _ -> (current_x, current_y))
  in
  let size = cell_size map in
  let color = enemy_color enemy.Enemy.kind in
  let radius = max 6 (size / 5) in
  set_color (rgb 34 23 35);
  fill_circle x y (radius + 3);
  set_color color;
  (match enemy.Enemy.kind with
  | Enemy.Grunt -> fill_circle x y radius
  | Enemy.Runner ->
      fill_poly
        [|
          (x - radius, y - radius); (x + radius + 2, y); (x - radius, y + radius);
        |]
  | Enemy.Tank -> fill_rect (x - radius) (y - radius) (2 * radius) (2 * radius)
  | Enemy.Shield ->
      fill_circle x y radius;
      set_color white;
      draw_circle x y (radius + 3)
  | Enemy.Titan ->
      fill_poly
        [|
          (x - radius - 4, y);
          (x - (radius / 2), y + radius);
          (x + (radius / 2), y + radius);
          (x + radius + 4, y);
          (x + (radius / 2), y - radius);
          (x - (radius / 2), y - radius);
        |]);
  let max_hp = enemy.Enemy.initial_health in
  let bar_width = max 10 (size - 10) in
  fill_box bg
    {
      rx = x - (bar_width / 2);
      ry = y + (size / 2) - 7;
      rw = bar_width;
      rh = 5;
    };
  fill_box green
    {
      rx = x - (bar_width / 2);
      ry = y + (size / 2) - 7;
      rw = bar_width * enemy.Enemy.health / max_hp;
      rh = 5;
    }

(** [selected_tower game selected] is the selected tower if any. *)
let selected_tower game selected =
  match selected with
  | None -> None
  | Some p ->
      List.find_opt
        (fun tower -> equal_position p tower.Tower.position)
        (Game.towers game)

(** [targeting_name mode] is a short display name. *)
let targeting_name = function
  | Tower.First -> "First"
  | Tower.Last -> "Last"
  | Tower.Strongest -> "Strongest"

(** [kind_note kind] gives a one-line description. *)
let kind_note = function
  | Tower.Cannon -> "Balanced damage and range."
  | Tower.Sniper -> "Long range, heavy hits."
  | Tower.Rapid -> "Fast, short-range twin shots."
  | Tower.Mortar -> "Area splash damage."
  | Tower.Tesla -> "Zaps all enemies in range."

(** [rotate_targeting mode] advances to the next targeting priority. *)
let rotate_targeting = function
  | Tower.First -> Tower.Last
  | Tower.Last -> Tower.Strongest
  | Tower.Strongest -> Tower.First

(** [draw_panel_header game] draws resources and current wave. *)
let draw_panel_header game =
  fill_box panel_bg { rx = panel_left; ry = 8; rw = panel_width; rh = 704 };
  write_fitted gold 860 682 174 (Printf.sprintf "Gold: $%d" (Game.gold game));
  write_fitted red 1040 682 144 (Printf.sprintf "Lives: %d" (Game.lives game));
  write_fitted white 860 655 174
    (Printf.sprintf "%s | %s %d"
       (Game.difficulty_name (Game.difficulty game))
       (if Game.endless game then "Endless" else "Wave")
       (Game.wave game));
  write_fitted soft 1040 655 144
    (Printf.sprintf "Enemies: %d" (List.length (Game.enemies game)));
  for i = 0 to 4 do
    fill_box
      (if Game.endless game || i < Game.wave game then teal else card_alt)
      { rx = 860 + (i * 66); ry = 630; rw = 60; rh = 10 }
  done;
  center_text white { rx = 860; ry = 601; rw = 324; rh = 27 } "BUILD TOWERS"

(** [draw_build_palette game view] draws purchase controls. *)
let draw_build_palette game view =
  List.iter
    (fun (kind, rect) ->
      let affordable =
        Game.gold game >= Tower.price kind && Game.status game = Game.Running
      in
      let selected = view = Build_view kind in
      fill_box (if affordable then card_alt else disabled) rect;
      outline_box (if selected then tower_color kind else outline) rect;
      fill_box (tower_color kind)
        { rx = rect.rx + 4; ry = rect.ry + 5; rw = 3; rh = rect.rh - 10 };
      center_text white
        { rect with ry = rect.ry + 22; rh = 22 }
        (Tower.name kind);
      center_text
        (if affordable then gold else soft)
        { rect with ry = rect.ry + 2; rh = 20 }
        (Printf.sprintf "$%d" (Tower.price kind)))
    build_rows

(** [draw_main_controls game autoplay] paints simulation and utility buttons. *)
let draw_main_controls game autoplay =
  button
    ~fill_color:
      (if Game.status game <> Game.Running then disabled
       else if autoplay then teal
       else card_alt)
    ~text_color:(if autoplay then bg else white)
    auto_button
    (if Game.status game <> Game.Running then "Game Complete"
     else if autoplay then "Pause"
     else "Play");
  button restart_button "Restart";
  button help_button "Help";
  button enemy_button "Enemies";
  button menu_button "Main Menu";
  button quit_button "Quit"

(** [with_card_frame title body] paints a dismissible information panel. *)
let with_card_frame title body =
  fill_box card_bg context_rect;
  outline_box outline context_rect;
  fill_box card_alt { context_rect with ry = 446; rh = 42 };
  center_text white { rx = 870; ry = 446; rw = 260; rh = 42 } title;
  button ~fill_color:panel_bg card_close_button "X";
  body ()

(** [draw_lines lines] writes the card contents with consistent spacing. *)
let draw_lines lines =
  List.iteri
    (fun i (color, line) -> write_fitted color 874 (426 - (i * 22)) 296 line)
    lines

(** [enemy_note kind] describes the enemy movement and ability. *)
let enemy_note = function
  | Enemy.Grunt -> "1 tile/tick"
  | Enemy.Runner -> "2 tiles/tick"
  | Enemy.Tank -> "1 tile/2 ticks"
  | Enemy.Shield -> "1 tile/2 ticks; -4 damage/hit"
  | Enemy.Titan -> "1 tile/3 ticks; boss"

(** [draw_enemy_card game] lists scaled health, rewards and enemy abilities. *)
let draw_enemy_card game =
  fill_box card_bg enemy_rect;
  outline_box outline enemy_rect;
  fill_box card_alt { enemy_rect with ry = 582; rh = 42 };
  center_text white { rx = 870; ry = 582; rw = 260; rh = 42 } "Enemy Guide";
  button ~fill_color:panel_bg enemy_close "X";
  center_text soft { rx = 900; ry = 552; rw = 92; rh = 25 } "Enemy";
  center_text soft { rx = 992; ry = 552; rw = 78; rh = 25 } "Health";
  center_text gold { rx = 1070; ry = 552; rw = 104; rh = 25 } "Kill reward";
  List.iteri
    (fun i kind ->
      let top = 549 - (i * 61) in
      let cx = 886 and cy = top - 29 in
      let row = { rx = 870; ry = top - 56; rw = 304; rh = 56 } in
      fill_box (if i mod 2 = 0 then panel_bg else card_alt) row;
      set_color bg;
      fill_circle cx cy 14;
      set_color (enemy_color kind);
      (match kind with
      | Enemy.Runner ->
          fill_poly [| (cx - 6, cy - 9); (cx - 6, cy + 9); (cx + 12, cy) |]
      | Enemy.Tank -> fill_rect (cx - 9) (cy - 9) 18 18
      | Enemy.Shield ->
          fill_circle cx cy 8;
          set_color white;
          draw_circle cx cy 11
      | Enemy.Titan ->
          fill_poly
            [|
              (cx - 11, cy);
              (cx - 6, cy + 9);
              (cx + 6, cy + 9);
              (cx + 11, cy);
              (cx + 6, cy - 9);
              (cx - 6, cy - 9);
            |]
      | Enemy.Grunt -> fill_circle cx cy 9);
      center_text white
        { rx = 900; ry = top - 27; rw = 92; rh = 24 }
        (Enemy.name kind);
      center_text white
        { rx = 992; ry = top - 27; rw = 78; rh = 24 }
        (string_of_int (Game.enemy_health game kind));
      center_text gold
        { rx = 1070; ry = top - 27; rw = 104; rh = 24 }
        (Printf.sprintf "$%d" (Game.enemy_reward game kind));
      write soft 908 (top - 45) (enemy_note kind))
    [ Enemy.Grunt; Enemy.Runner; Enemy.Tank; Enemy.Shield; Enemy.Titan ];
  center_text soft
    { rx = 870; ry = 218; rw = 304; rh = 23 }
    (if Game.endless game then "Stats for new spawns only."
     else "Gold earned per enemy defeated.")

(** [draw_build_card kind] shows tower stats before purchase. *)
let draw_build_card kind =
  with_card_frame
    (Tower.name kind ^ " Tower")
    (fun () ->
      draw_lines
        [
          (white, kind_note kind);
          (gold, Printf.sprintf "Cost: $%d" (Tower.price kind));
          ( soft,
            Printf.sprintf "Damage: %d%s" (Tower.base_damage kind)
              (if kind = Tower.Rapid then " x 2" else "") );
          (soft, Printf.sprintf "Range: %.1f tiles" (Tower.base_range kind));
          ( soft,
            Printf.sprintf "Attack interval: %d tick(s)"
              (Tower.attack_interval kind) );
          (dim, "Hover over green tiles for range.");
          (dim, "Click a tile to build; Esc cancels.");
        ])

(** [draw_tower_card game tower] shows placed tower statistics and actions. *)
let draw_tower_card game tower =
  with_card_frame
    (Tower.name tower.Tower.kind ^ " Tower")
    (fun () ->
      let max_level = tower.Tower.level >= 3 in
      let can_upgrade =
        (not max_level)
        && Game.gold game >= Tower.upgrade_cost tower
        && Game.status game = Game.Running
      in
      draw_lines
        [
          (gold, Printf.sprintf "Level %d / 3" tower.Tower.level);
          ( soft,
            Printf.sprintf "Damage: %d%s" tower.Tower.damage
              (if tower.Tower.kind = Tower.Rapid then " x 2" else "") );
          (soft, Printf.sprintf "Range: %.1f tiles" tower.Tower.range);
          ( soft,
            Printf.sprintf "Attack interval: %d tick(s)"
              (Tower.attack_interval tower.Tower.kind) );
          ( soft,
            Printf.sprintf "Targeting: %s"
              (targeting_name tower.Tower.targeting) );
          (soft, Printf.sprintf "Sell value: $%d" (Tower.refund tower));
          ( gold,
            if max_level then "Fully upgraded"
            else Printf.sprintf "Upgrade: $%d" (Tower.upgrade_cost tower) );
        ];
      button
        ~fill_color:(if can_upgrade then teal else disabled)
        ~text_color:(if can_upgrade then bg else soft)
        card_upgrade_button
        (if max_level then "Max Level" else "Upgrade");
      button card_target_button "Target";
      button ~fill_color:(rgb 119 54 66) card_sell_button "Sell")

(** [draw_upgrade_card game tower] previews the exact upgrade. *)
let draw_upgrade_card game tower =
  with_card_frame "Upgrade Tower" (fun () ->
      match Tower.upgrade tower with
      | Error _ ->
          draw_lines [ (white, "Maximum level reached.") ];
          button card_cancel_button "Close"
      | Ok upgraded ->
          let cost = Tower.upgrade_cost tower in
          let affordable = Game.gold game >= cost in
          draw_lines
            [
              ( white,
                Printf.sprintf "Level %d -> %d" tower.Tower.level
                  upgraded.Tower.level );
              ( green,
                Printf.sprintf "Damage: %d -> %d" tower.Tower.damage
                  upgraded.Tower.damage );
              ( green,
                Printf.sprintf "Range: %.1f -> %.1f" tower.Tower.range
                  upgraded.Tower.range );
              (gold, Printf.sprintf "Cost: $%d" cost);
              (soft, Printf.sprintf "Available gold: $%d" (Game.gold game));
            ];
          button
            ~fill_color:(if affordable then teal else disabled)
            ~text_color:(if affordable then bg else soft)
            card_confirm_button "Confirm";
          button card_cancel_button "Cancel")

(** [draw_sell_card tower] previews a refund without claiming a route change. *)
let draw_sell_card tower =
  with_card_frame "Sell Tower" (fun () ->
      draw_lines
        [
          (white, Tower.name tower.Tower.kind);
          (gold, Printf.sprintf "Refund: $%d" (Tower.refund tower));
          (soft, "This removes the tower permanently.");
          (soft, "On branching maps, a shorter route");
          (soft, "may become available again.");
        ];
      button ~fill_color:(rgb 119 54 66) card_confirm_button "Confirm Sale";
      button card_cancel_button "Cancel")

(** [draw_context_card game view] paints only the active contextual panel. *)
let draw_context_card game = function
  | No_view -> ()
  | Enemy_view -> draw_enemy_card game
  | Build_view kind -> draw_build_card kind
  | Tower_view p ->
      Option.iter (draw_tower_card game) (selected_tower game (Some p))
  | Upgrade_view p ->
      Option.iter (draw_upgrade_card game) (selected_tower game (Some p))
  | Sell_view p -> Option.iter draw_sell_card (selected_tower game (Some p))

(** [draw_effects game previous fraction] paints recent shots and damage
    markers. *)
let draw_effects game previous fraction =
  let map = Game.map game in
  if fraction < 0.8 && Game.tick previous <> Game.tick game then
    List.iter
      (fun shot ->
        let ox, oy = cell_center map shot.Game.origin in
        let tx, ty = cell_center map shot.Game.destination in
        let lerp a b f = a + int_of_float (float_of_int (b - a) *. f) in
        set_color (tower_color shot.Game.weapon);
        match shot.Game.weapon with
        | Tower.Sniper | Tower.Tesla ->
            set_line_width 2;
            moveto ox oy;
            lineto tx ty;
            set_line_width 1
        | Tower.Mortar ->
            let f = min 1.0 (fraction /. 0.55) in
            fill_circle (lerp ox tx f) (lerp oy ty f) 4;
            if fraction > 0.45 then draw_circle tx ty 18
        | _ ->
            let f = min 1.0 (fraction /. 0.55) in
            fill_circle (lerp ox tx f) (lerp oy ty f) 4)
      (Game.shots game);
  if fraction < 0.65 && Game.tick previous <> Game.tick game then
    List.iter
      (fun old ->
        match
          List.find_opt
            (fun current -> current.Enemy.id = old.Enemy.id)
            (Game.enemies game)
        with
        | Some current when current.Enemy.health < old.Enemy.health ->
            let x, y = cell_center map (Game.enemy_position game current) in
            set_color gold;
            draw_circle x y 18;
            write white (x - 10) (y + 16)
              (Printf.sprintf "-%d" (old.Enemy.health - current.Enemy.health))
        | _ -> ())
      (Game.enemies previous)

(** [draw game previous fraction hover selected panel_view autoplay message]
    redraws the whole scene. *)
let draw game previous fraction hover selected panel_view autoplay message =
  clear_canvas bg;
  draw_title ();
  draw_grid game hover selected;
  let map = Game.map game in
  (match selected_tower game selected with
  | Some tower ->
      draw_range map tower.Tower.position tower.Tower.range
        (tower_color tower.Tower.kind)
  | None -> (
      match (panel_view, hover) with
      | Build_view kind, Some p when Map.can_place_tower map p ->
          draw_range map p (Tower.base_range kind) (tower_color kind)
      | _ -> ()));
  List.iter (draw_tower_icon map) (Game.towers game);
  List.iter (draw_enemy_icon game previous fraction) (Game.enemies game);
  draw_effects game previous fraction;
  draw_panel_header game;
  if panel_view <> Enemy_view then draw_build_palette game panel_view;
  draw_context_card game panel_view;
  draw_main_controls game autoplay;
  fill_box panel_bg { rx = 20; ry = 18; rw = 794; rh = 78 };
  write_fitted
    (if Game.lost game then red else if Game.won game then green else white)
    34 62 766 message;
  write soft 34 36
    (match Game.status game with
    | Game.Running -> "Click Help for instructions and shortcuts."
    | Game.Won -> "Victory! Restart to play again or try another map."
    | Game.Lost -> "Defeat. Restart to try a different defense.");
  if Game.status game <> Game.Running then (
    let overlay = end_overlay in
    fill_box panel_bg overlay;
    outline_box (if Game.won game then green else red) overlay;
    center_text white
      { overlay with ry = 444; rh = 38 }
      (if Game.won game then "Victory" else "Defeat");
    center_text soft
      { overlay with ry = 408; rh = 32 }
      (if Game.won game then "All five waves cleared."
       else "The base has fallen.");
    center_text soft
      { overlay with ry = 378; rh = 26 }
      (Printf.sprintf "Wave %d | Kills %d | Ticks %d" (Game.wave game)
         (Game.defeated game) (Game.tick game));
    if Game.won game then
      button ~fill_color:teal ~text_color:bg endless_button "Endless Mode";
    button (end_menu_button (Game.won game)) "Main Menu");
  ()

(* Each menu choice is a complete map; the first uses the CLI-selected map. *)
let map_choices =
  [
    ("Classic", "Long road, ample space", None);
    ("Crossroads", "Build to force detours", Some "maps/crossroads.map");
    ("Narrow Pass", "Few sites, short route", Some "maps/narrow.map");
  ]

let menu_start = { rx = 834; ry = 116; rw = 342; rh = 52 }
let menu_help = { rx = 834; ry = 58; rw = 165; rh = 44 }
let menu_quit = { rx = 1011; ry = 58; rw = 165; rh = 44 }

(** [map_choice_rect i] locates the map selector at index [i]. *)
let map_choice_rect i = { rx = 64; ry = 542 - (i * 142); rw = 730; rh = 128 }

(** [difficulty_rect i] locates a difficulty selector at index [i]. *)
let difficulty_rect i = { rx = 834; ry = 542 - (i * 142); rw = 342; rh = 128 }

(** [selection_card rect active] paints a selectable card and its status marker.
*)
let selection_card rect active =
  fill_box (if active then rgb 34 63 76 else card_bg) rect;
  outline_box (if active then teal else outline) rect;
  let x = rect.rx + rect.rw - 22 and y = rect.ry + rect.rh - 22 in
  set_color (if active then teal else dim);
  draw_circle x y 7;
  if active then fill_circle x y 4

(** [map_preview rect map_result] draws a loaded map or an error label. *)
let map_preview rect map_result =
  fill_box bg rect;
  match map_result with
  | Error _ -> center_text soft rect "Map preview unavailable"
  | Ok map ->
      let size =
        max 1
          (min
             ((rect.rw - 12) / Map.width map)
             ((rect.rh - 12) / Map.height map))
      in
      let left = rect.rx + ((rect.rw - (size * Map.width map)) / 2) in
      let bottom = rect.ry + ((rect.rh - (size * Map.height map)) / 2) in
      for y = 0 to Map.height map - 1 do
        for x = 0 to Map.width map - 1 do
          let color =
            match Map.get_tile map { x; y } with
            | Some Buildable -> grass2
            | Some Path -> road
            | Some Start -> teal
            | Some Base -> red
            | _ -> blocked1
          in
          fill_box color
            {
              rx = left + (x * size);
              ry = bottom + ((Map.height map - 1 - y) * size);
              rw = max 1 (size - 1);
              rh = max 1 (size - 1);
            }
        done
      done

(** [draw_menu previews choice difficulty message] draws aligned map and
    difficulty cards. *)
let draw_menu previews choice difficulty message =
  clear_canvas bg;
  draw_title ();
  write white 64 690 "SELECT MAP";
  write white 834 690 "SELECT DIFFICULTY";
  List.iteri
    (fun i (name, description, _) ->
      let rect = map_choice_rect i in
      selection_card rect (i = choice);
      map_preview
        { rx = rect.rx + 14; ry = rect.ry + 14; rw = 208; rh = 100 }
        (List.nth previews i);
      write
        (if i = choice then teal else white)
        (rect.rx + 244) (rect.ry + 82) name;
      write_fitted soft (rect.rx + 244) (rect.ry + 52) (rect.rw - 262)
        description;
      write dim (rect.rx + 244) (rect.ry + 24)
        (if i = choice then "Selected map" else "Click to select"))
    map_choices;
  List.iteri
    (fun i mode ->
      let rect = difficulty_rect i in
      selection_card rect (mode = difficulty);
      write
        (if mode = difficulty then teal else white)
        (rect.rx + 18) (rect.ry + 98)
        (Game.difficulty_name mode);
      write gold (rect.rx + 18) (rect.ry + 72)
        (Printf.sprintf "Gold $%d   |   Lives %d" (Game.starting_gold mode)
           (Game.starting_lives mode));
      write_fitted soft (rect.rx + 18) (rect.ry + 46) (rect.rw - 36)
        (Printf.sprintf "Enemy HP %d%%   |   Rewards %d%%"
           (Game.health_percent mode) (Game.reward_percent mode));
      write soft (rect.rx + 18) (rect.ry + 20)
        (Printf.sprintf "Game speed %.2fx" (0.32 /. Game.tick_seconds mode)))
    [ Game.Easy; Game.Medium; Game.Hard ];
  fill_box panel_bg { rx = 64; ry = 58; rw = 730; rh = 110 };
  write teal 82 134 "READY TO PLAY";
  write_fitted soft 82 101 694 message;
  write dim 82 76 "Defend the base through five waves of enemies.";
  button ~fill_color:teal ~text_color:bg menu_start "Start Game";
  button menu_help "How to Play";
  button menu_quit "Quit";
  synchronize ()

(** [draw_help_page ()] displays an illustrated guide and shortcut tiles. *)
let draw_help_page () =
  clear_canvas bg;
  draw_title ();
  write white 64 682 "HOW TO PLAY";
  write soft 64 654
    "Build a defense, survive five waves, then challenge yourself in endless \
     mode.";
  button help_close "X";
  let section x y number title =
    let rect = { rx = x; ry = y; rw = 540; rh = 224 } in
    fill_box panel_bg rect;
    outline_box outline rect;
    let badge = { rx = x + 18; ry = y + 178; rw = 34; rh = 30 } in
    fill_box card_alt badge;
    center_text teal badge number;
    write white (x + 66) (y + 187) title;
    fill_box outline { rx = x + 18; ry = y + 164; rw = 504; rh = 1 }
  in
  let line x y label =
    let right = if x < 636 then 586 else 1158 in
    write_fitted soft x y (right - x) label
  in
  section 64 402 "01" "BUILD YOUR DEFENSE";
  List.iteri
    (fun i (color, label) ->
      let x = 86 + (i * 100) in
      let tile = { rx = x + 20; ry = 510; rw = 56; rh = 34 } in
      if i >= 3 then draw_endpoint tile color label
      else (
        fill_box color tile;
        outline_box outline tile;
        if i = 0 then center_text white tile "+"
        else if i = 1 then (
          set_color teal;
          set_line_width 3;
          moveto (tile.rx + 5) 527;
          lineto (tile.rx + tile.rw - 5) 527;
          set_line_width 1));
      let tw, _ = text_size label in
      write soft (x + ((96 - tw) / 2)) 488 label)
    [
      (grass2, "Buildable");
      (road, "Route");
      (blocked1, "Blocked");
      (teal, "Spawn");
      (red, "Base");
    ];
  line 86 456 "Pick a tower. Hover to preview its range.";
  line 86 433 "Build on green tiles; never block all enemy routes.";
  section 636 402 "02" "MANAGE TOWERS";
  List.iteri
    (fun i (label, detail, color) ->
      let y = 519 - (i * 38) in
      let rect = { rx = 658; ry = y; rw = 92; rh = 28 } in
      button ~fill_color:card_alt ~border:color rect label;
      line 766 (y + 8) detail)
    [
      ("Upgrade", "More damage and range (max L3).", teal);
      ("Target", "First, Last or Strongest enemy.", blue);
      ("Sell", "Recover half the invested gold.", red);
    ];
  line 658 416 "Select a tower. Esc clears selection.";
  section 64 158 "03" "SURVIVE THE WAVES";
  for i = 0 to 4 do
    let rect = { rx = 86 + (i * 66); ry = 270; rw = 56; rh = 32 } in
    fill_box (if i = 4 then gold else card_alt) rect;
    center_text (if i = 4 then bg else white) rect (string_of_int (i + 1))
  done;
  write teal 426 280 "ENDLESS >";
  line 86 244 "Kills earn gold. Enemies reaching Base cost one life.";
  line 86 220 "Survive five waves with at least one life to win.";
  line 86 196 "Endless: more HP and faster spawns.";
  line 86 172 "Difficulty changes HP, gold, lives and speed.";
  section 636 158 "04" "KEYBOARD SHORTCUTS";
  List.iteri
    (fun i (key, description) ->
      let col = i mod 2 and row = i / 2 in
      let x = 658 + (col * 252) and y = 282 - (row * 36) in
      let rect = { rx = x; ry = y; rw = 110; rh = 27 } in
      fill_box card_alt rect;
      outline_box outline rect;
      let tw, th = text_size key in
      write white
        (rect.rx + ((rect.rw - tw) / 2))
        (rect.ry + ((rect.rh - th) / 2) - 2)
        key;
      write soft (x + 120) (y + 7) description)
    [
      ("1-5", "Pick tower");
      ("P / Space", "Play / pause");
      ("E", "Enemy guide");
      ("H", "Help");
      ("Esc", "Close / clear");
      ("R", "Restart");
      ("M", "Main menu");
      ("Q", "Quit");
    ];
  fill_box card_bg { rx = 64; ry = 58; rw = 1112; rh = 76 };
  write teal 86 106 "YOUR GAME IS PAUSED WHILE HELP IS OPEN";
  write_fitted soft 86 78 1068
    "Press Esc to return to your previous screen. Leaving for the main menu \
     discards progress.";
  synchronize ()

(** [draw_dialog overlay] displays a confirmation without changing game state.
*)
let draw_dialog overlay =
  let rect = { rx = 360; ry = 220; rw = 520; rh = 340 } in
  let title, lines, confirm =
    match overlay with
    | Leave_prompt ->
        ( "Return to Main Menu?",
          [
            "Your current game progress will be lost.";
            "Choose Cancel to continue playing.";
          ],
          "Leave Game" )
    | Restart_prompt ->
        ( "Restart Game?",
          [
            "Your current progress will be lost.";
            "The same map and difficulty will start again.";
          ],
          "Restart" )
    | Quit_prompt ->
        ( "Quit Game?",
          [
            "Your current game progress will be lost.";
            "Choose Cancel to continue playing.";
          ],
          "Quit" )
    | Endless_prompt ->
        ( "Endless Mode",
          [
            "Keep towers, upgrades, gold and remaining lives.";
            "Every wave lasts 36 simulation ticks.";
            "Wave 6: 140% of difficulty-adjusted enemy HP.";
            "Each following wave adds another 40% of base HP.";
            "Enemies spawn every 5 ticks at first, then more often.";
            "Individual movement speeds stay the same.";
            "Survive until all remaining lives are lost.";
          ],
          "Continue" )
    | Normal | Help_page -> ("", [], "")
  in
  fill_box panel_bg rect;
  outline_box teal rect;
  center_text white { rect with ry = 508; rh = 40 } title;
  List.iteri
    (fun i line ->
      center_text soft { rect with ry = 476 - (i * 26); rh = 24 } line)
    lines;
  button ~fill_color:teal ~text_color:bg dialog_confirm confirm;
  button dialog_cancel "Cancel";
  synchronize ()

(** [run initial] opens the menu and interactive tower defense game. *)
let run initial =
  open_graph (Printf.sprintf " %dx%d" window_width window_height);
  set_window_title "Tower Defense";
  update_viewport ();
  auto_synchronize false;
  let previews =
    List.map
      (fun (_, _, file) ->
        match file with
        | None -> Ok (Game.map initial)
        | Some file -> Parser.load file)
      map_choices
  in
  let game = ref initial
  and previous = ref initial
  and restart_state = ref initial in
  let menu = ref true and map_choice = ref 0 and difficulty = ref Game.Easy in
  let animation_start = ref (Unix.gettimeofday ())
  and last_tick = ref (Unix.gettimeofday ()) in
  let selected = ref None and view = ref No_view and autoplay = ref false in
  let running = ref true and mouse_down = ref false in
  let overlay = ref Normal in
  let message = ref "Choose a map and difficulty." in
  let clear () =
    selected := None;
    view := No_view
  in
  let reset_clock () =
    last_tick := Unix.gettimeofday ();
    animation_start := !last_tick
  in
  let set_game state =
    game := state;
    previous := state;
    clear ();
    autoplay := false;
    reset_clock ()
  in
  let replace result success =
    match result with
    | Ok updated ->
        game := updated;
        previous := updated;
        message := success
    | Error error -> message := error
  in
  let start () =
    let _, _, file = List.nth map_choices !map_choice in
    let map =
      match file with
      | None -> Ok (Game.map initial)
      | Some file -> Parser.load file
    in
    match Result.bind map (Game.create_with_difficulty !difficulty) with
    | Error error -> message := error
    | Ok state ->
        restart_state := state;
        set_game state;
        menu := false;
        message := "Choose a tower to start building."
  in
  let show_menu () =
    menu := true;
    autoplay := false;
    clear ();
    message := "Choose a map and difficulty."
  in
  let restart () =
    set_game !restart_state;
    message := "Game restarted."
  in
  (* An overlay freezes ticks without changing the play/pause preference. *)
  let close_overlay () =
    overlay := Normal;
    reset_clock ()
  in
  let request_menu () =
    if Game.status !game = Game.Running then overlay := Leave_prompt
    else show_menu ()
  in
  let request_restart () =
    if Game.status !game = Game.Running then overlay := Restart_prompt
    else restart ()
  in
  let request_quit () =
    if (not !menu) && Game.status !game = Game.Running then
      overlay := Quit_prompt
    else running := false
  in
  let confirm_overlay () =
    let action = !overlay in
    close_overlay ();
    match action with
    | Leave_prompt -> show_menu ()
    | Restart_prompt -> restart ()
    | Quit_prompt -> running := false
    | Endless_prompt -> (
        match Game.continue_endless !game with
        | Ok updated ->
            set_game updated;
            message := "Endless mode: press Play to begin."
        | Error error -> message := error)
    | Normal | Help_page -> ()
  in
  let click_overlay x y =
    match !overlay with
    | Normal -> ()
    | Help_page -> if contains help_close x y then close_overlay ()
    | Leave_prompt | Restart_prompt | Quit_prompt | Endless_prompt ->
        if contains dialog_confirm x y then confirm_overlay ()
        else if contains dialog_cancel x y then close_overlay ()
  in
  let advance () =
    if Game.status !game = Game.Running then (
      previous := !game;
      animation_start := Unix.gettimeofday ();
      game := Game.next_tick !game;
      if Game.won !game || Game.lost !game then (
        autoplay := false;
        clear ();
        message := if Game.won !game then "Victory!" else "Defeat."))
  in
  let toggle_play () =
    if Game.status !game = Game.Running then (
      autoplay := not !autoplay;
      reset_clock ())
  in
  let choose kind =
    if !view = Build_view kind then clear ()
    else (
      selected := None;
      view := Build_view kind)
  in
  let toggle_panel panel =
    if !view = panel then clear ()
    else (
      selected := None;
      view := panel)
  in
  let manage x y =
    let frame = if !view = Enemy_view then enemy_rect else context_rect in
    let close = if !view = Enemy_view then enemy_close else card_close_button in
    if !view = No_view || not (contains frame x y) then false
    else (
      (if contains close x y then clear ()
       else
         match !view with
         | Tower_view p ->
             Option.iter
               (fun tower ->
                 if Game.status !game = Game.Running then
                   if
                     contains card_upgrade_button x y
                     && tower.Tower.level < 3
                     && Game.gold !game >= Tower.upgrade_cost tower
                   then view := Upgrade_view p
                   else if contains card_target_button x y then
                     replace
                       (Game.set_targeting !game p
                          (rotate_targeting tower.Tower.targeting))
                       "Target updated."
                   else if contains card_sell_button x y then
                     view := Sell_view p)
               (selected_tower !game (Some p))
         | Upgrade_view p -> (
             if contains card_cancel_button x y then view := Tower_view p
             else if contains card_confirm_button x y then
               match Game.upgrade_tower !game p with
               | Ok updated ->
                   game := updated;
                   previous := updated;
                   view := Tower_view p;
                   message := "Tower upgraded."
               | Error error -> message := error)
         | Sell_view p -> (
             if contains card_cancel_button x y then view := Tower_view p
             else if contains card_confirm_button x y then
               match Game.sell_tower !game p with
               | Ok updated ->
                   game := updated;
                   previous := updated;
                   clear ();
                   message := "Tower sold."
               | Error error -> message := error)
         | No_view | Build_view _ | Enemy_view -> ());
      true)
  in
  let click_menu x y =
    if contains menu_start x y then start ()
    else if contains menu_help x y then overlay := Help_page
    else if contains menu_quit x y then running := false
    else (
      List.iteri
        (fun i _ -> if contains (map_choice_rect i) x y then map_choice := i)
        map_choices;
      List.iteri
        (fun i mode ->
          if contains (difficulty_rect i) x y then difficulty := mode)
        [ Game.Easy; Game.Medium; Game.Hard ])
  in
  let click_game x y =
    if
      Game.status !game <> Game.Running
      && contains (end_menu_button (Game.won !game)) x y
    then show_menu ()
    else if Game.won !game && contains endless_button x y then
      overlay := Endless_prompt
    else if contains menu_button x y then request_menu ()
    else if contains quit_button x y then request_quit ()
    else if contains restart_button x y then request_restart ()
    else if contains help_button x y then overlay := Help_page
    else if contains enemy_button x y then toggle_panel Enemy_view
    else if contains auto_button x y then toggle_play ()
    else if Game.status !game <> Game.Running then ()
    else if manage x y then ()
    else
      match List.find_opt (fun (_, rect) -> contains rect x y) build_rows with
      | Some (kind, _) -> choose kind
      | None -> (
          match mouse_tile (Game.map !game) x y with
          | None -> clear ()
          | Some p -> (
              match selected_tower !game (Some p) with
              | Some _ ->
                  if !selected = Some p then clear ()
                  else (
                    selected := Some p;
                    view := Tower_view p)
              | None -> (
                  match !view with
                  | Build_view kind ->
                      if Map.can_place_tower (Game.map !game) p then
                        replace
                          (Game.place_tower_kind !game kind p)
                          (Tower.name kind ^ " built.")
                      else clear ()
                  | _ -> clear ())))
  in
  let key pressed =
    if !overlay <> Normal then
      match (pressed, !overlay) with
      | '\027', _ | ('h' | 'H'), Help_page -> close_overlay ()
      | ( ('\r' | '\n'),
          (Leave_prompt | Restart_prompt | Quit_prompt | Endless_prompt) ) ->
          confirm_overlay ()
      | _ -> ()
    else
      match pressed with
      | 'q' | 'Q' -> request_quit ()
      | 'h' | 'H' -> overlay := Help_page
      | _ when !menu -> ()
      | 'p' | 'P' | ' ' -> toggle_play ()
      | 'r' | 'R' -> request_restart ()
      | 'e' | 'E' -> toggle_panel Enemy_view
      | 'm' | 'M' -> request_menu ()
      | '\027' | 'c' | 'C' -> clear ()
      | '1' -> choose Tower.Cannon
      | '2' -> choose Tower.Sniper
      | '3' -> choose Tower.Rapid
      | '4' -> choose Tower.Mortar
      | '5' -> choose Tower.Tesla
      | _ -> ()
  in
  (try
     while !running do
       update_viewport ();
       let event = wait_next_event [ Poll ] in
       let mouse_x, mouse_y =
         logical_mouse_position event.mouse_x event.mouse_y
       in
       if event.button && not !mouse_down then
         if !overlay <> Normal then click_overlay mouse_x mouse_y
         else if !menu then click_menu mouse_x mouse_y
         else click_game mouse_x mouse_y;
       mouse_down := event.button;
       if event.keypressed then key (read_key ());
       let now = Unix.gettimeofday () in
       let interval = Game.tick_seconds (Game.difficulty !game) in
       if
         !overlay = Normal && (not !menu) && !autoplay
         && now -. !last_tick >= interval
       then (
         last_tick := now;
         advance ());
       if !running then
         if !overlay = Help_page then draw_help_page ()
         else (
           (if !menu then draw_menu previews !map_choice !difficulty !message
            else
              let hover =
                mouse_tile (Game.map !game) mouse_x mouse_y
              in
              let fraction =
                min 1.0 (max 0.0 ((now -. !animation_start) /. interval))
              in
              draw !game !previous fraction hover !selected !view !autoplay
                !message);
           if !overlay <> Normal then draw_dialog !overlay else synchronize ());
       Unix.sleepf 0.025
     done
   with Graphic_failure message -> prerr_endline ("Graphics error: " ^ message));
  try close_graph () with Graphic_failure _ -> ()
