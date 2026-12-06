(** [parse_string input] parses '.', '#', 'S', 'B', and 'T' tiles and requires
    a spawn-to-base route. Blank interior lines are invalid. *)
val parse_string : string -> (Map.t, string) result

(** [load filename] reads and validates the indicated text map file. *)
val load : string -> (Map.t, string) result