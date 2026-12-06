(** [find_path map] is a lowest-cost spawn-to-base route, if one exists. *)
val find_path : Map.t -> Game_types.position list option

(** [find_route map ~start ~blocked] is a lowest-cost route from [start] to the
    base that avoids every coordinate in [blocked], or None if unreachable. *)
val find_route : Map.t -> start:Game_types.position ->
  blocked:Game_types.position list -> Game_types.position list option
