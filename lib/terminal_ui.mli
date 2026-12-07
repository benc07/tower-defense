(** Parser and renderer for the optional headless terminal frontend. *)
type command =
  | Show
  | Place of Game_types.position
  | Build of Tower.kind * Game_types.position
  | Upgrade of Game_types.position
  | Sell of Game_types.position
  | Target of Game_types.position * Tower.targeting
  | Next
  | Steps of int
  | Save of string
  | Load of string
  | Endless
  | Help
  | Quit

val parse_command : string -> (command, string) result
(** [parse_command input] parses a user command, reporting invalid syntax. *)

val render : Game.t -> string
(** [render game] renders the board and resources as an ASCII string. *)

val help : string
(** [help] is a command summary. *)

val advance : int -> Game.t -> Game.t
(** [advance n game] runs up to [n] ticks. *)

val run : Game.t -> unit
(** [run game] starts an interactive text-based game session. *)
