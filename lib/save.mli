(** [save filename game] writes the TD4 text format to [filename]. *)
val save : string -> Game.t -> (unit, string) result

(** [load filename] reads and validates a saved game. *)
val load : string -> (Game.t, string) result
