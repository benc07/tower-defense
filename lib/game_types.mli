(** Coordinates use x increasing right and y increasing downward. *)
type position = { x : int; y : int }

(** [Buildable] tiles may carry a tower or serve as a route before occupation. *)
type tile = Empty | Path | Start | Base | Buildable

(** [equal_position a b] holds if [a] and [b] denote the same tile. *)
val equal_position : position -> position -> bool
