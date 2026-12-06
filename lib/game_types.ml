(** Shared coordinates and terrain types. *)
type position = { x : int; y : int }
type tile = Empty | Path | Start | Base | Buildable

(** [equal_position a b] holds when both positions denote the same tile. *)
let equal_position a b = a.x = b.x && a.y = b.y
