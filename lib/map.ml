open Game_types

type t = { tiles : tile array array; width : int; height : int;
           start : position; base : position }

(** [width map] is the number of map columns. *)
let width map = map.width

(** [height map] is the number of map rows. *)
let height map = map.height

(** [in_bounds map p] holds if [p] lies on [map]. *)
let in_bounds map p = p.x >= 0 && p.y >= 0 && p.x < map.width && p.y < map.height

(** [get_tile map p] is the terrain at [p], or [None] off the board. *)
let get_tile map p = if in_bounds map p then Some map.tiles.(p.y).(p.x) else None

(** [can_place_tower map p] holds for a buildable tile. *)
let can_place_tower map p = get_tile map p = Some Buildable

(** [start_position map] is the spawn tile. *)
let start_position map = map.start

(** [base_position map] is the base tile. *)
let base_position map = map.base

(** [of_rows rows] validates a rectangular terrain grid with exactly one
    spawn and one base, returning the corresponding map or an error. *)
let of_rows rows =
  let height = List.length rows in
  let width = match rows with [] -> 0 | row :: _ -> List.length row in
  if height = 0 || width = 0 then Error "Map must have at least one row and column"
  else if height > 60 || width > 60 then Error "Map dimensions must be at most 60 by 60"
  else if List.exists (fun row -> List.length row <> width) rows then
    Error "Map rows must all have the same length"
  else
    let tiles = Array.of_list (List.map Array.of_list rows) in
    let starts = ref [] and bases = ref [] in
    Array.iteri (fun y row ->
      Array.iteri (fun x tile ->
        let p = { x; y } in
        if tile = Start then starts := p :: !starts;
        if tile = Base then bases := p :: !bases) row) tiles;
    match !starts, !bases with
    | [start], [base] -> Ok { tiles; width; height; start; base }
    | [], _ -> Error "Map is missing a spawn point (S)"
    | _, [] -> Error "Map is missing a base (B)"
    | _ :: _ :: _, _ -> Error "Map must contain exactly one spawn point (S)"
    | _, _ -> Error "Map must contain exactly one base (B)"

(** [to_string map] is a parseable map encoding without a trailing newline. *)
let to_string map =
  let tile_char = function
    | Empty -> '.' | Path -> '#' | Start -> 'S'
    | Base -> 'B' | Buildable -> 'T'
  in
  Array.to_list map.tiles
  |> List.map (fun row -> String.init (Array.length row) (fun x -> tile_char row.(x)))
  |> String.concat "\n"
