type kind = Grunt | Runner | Tank | Shield | Titan

(** Public snapshot of enemy state. [route] is the enemy's planned route. *)
type t = { id : int; health : int; path_index : int;
           initial_health : int; kind : kind; route : Game_types.position list; move_clock : int }

(** Reward for a grunt. *)
val reward : int

(** [name kind] is its display name. *)
val name : kind -> string

(** [max_health kind] is its initial health. *)
val max_health : kind -> int

(** [bounty kind] is gold earned on elimination. *)
val bounty : kind -> int

(** [interval kind] is the number of ticks required per tile movement. *)
val interval : kind -> int

(** [create id] constructs a basic grunt without an assigned route. *)
val create : int -> t

(** [spawn id kind route] constructs an enemy at the first tile of [route]. *)
val spawn : int -> kind -> Game_types.position list -> t

(** [position enemy] is its coordinate if its route contains that index. *)
val position : t -> Game_types.position option

(** [reroute enemy route] assigns a new route beginning at its current tile. *)
val reroute : t -> Game_types.position list -> t

(** [move enemy ~path_length] advances its movement timer or path index. *)
val move : t -> path_length:int -> t

(** [take_damage enemy amount] applies nonnegative damage, with four points of Shield armor
    (minimum one for positive hits), clamping health at zero. *)
val take_damage : t -> int -> t

(** [is_dead enemy] holds when health is zero. *)
val is_dead : t -> bool

(** [reached_base enemy ~path_length] holds at the last route position. *)
val reached_base : t -> path_length:int -> bool

(** [spawn_with_health id kind route health] creates a scaled enemy. *)
val spawn_with_health : int -> kind -> Game_types.position list -> int -> t