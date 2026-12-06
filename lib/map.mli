(** Immutable terrain, independent of tower occupancy. *)
type t

(** [of_rows rows] constructs a rectangular map (maximum 60 by 60) with exactly one S and B. *)
val of_rows : Game_types.tile list list -> (t, string) result

(** [width map] is its number of columns. *)
val width : t -> int

(** [height map] is its number of rows. *)
val height : t -> int

(** [in_bounds map position] tests board membership. *)
val in_bounds : t -> Game_types.position -> bool

(** [get_tile map position] returns a tile, or None if out of bounds. *)
val get_tile : t -> Game_types.position -> Game_types.tile option

(** [can_place_tower map position] tests whether terrain permits building. *)
val can_place_tower : t -> Game_types.position -> bool

(** [start_position map] is the spawn coordinate. *)
val start_position : t -> Game_types.position

(** [base_position map] is the goal coordinate. *)
val base_position : t -> Game_types.position

(** [to_string map] produces the standard text map encoding. *)
val to_string : t -> string
