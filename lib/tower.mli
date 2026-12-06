type kind = Cannon | Sniper | Rapid | Mortar | Tesla

type targeting = First | Last | Strongest

type t = { position : Game_types.position; range : float; damage : int;
           cost : int; kind : kind; level : int; targeting : targeting;
           cooldown : int }

(** The default cannon cost. *)
val cost : int

(** [name kind] is the kind's display name. *)
val name : kind -> string

(** [price kind] is its construction price. *)
val price : kind -> int

(** [base_damage kind] is its level-one damage. *)
val base_damage : kind -> int

(** [base_range kind] is its level-one range in tiles. *)
val base_range : kind -> float

(** [attack_interval kind] is the minimum number of ticks between shots. *)
val attack_interval : kind -> int

(** [create position] constructs a cannon. *)
val create : Game_types.position -> t

(** [create_kind kind position] constructs a specific kind of tower. *)
val create_kind : kind -> Game_types.position -> t

(** [in_range tower position] checks whether a target is in firing range. *)
val in_range : t -> Game_types.position -> bool

(** [attack tower enemy] applies a shot (two hits for Rapid). *)
val attack : t -> Enemy.t -> Enemy.t

(** [upgrade_cost tower] is the price of its next upgrade. *)
val upgrade_cost : t -> int

(** [refund tower] returns half the total construction and upgrade cost. *)
val refund : t -> int

(** [upgrade tower] returns an improved tower, or an error at level three. *)
val upgrade : t -> (t, string) result

(** [set_targeting tower mode] changes its target priority. *)
val set_targeting : t -> targeting -> t

(** [ready tower] holds if it can fire this tick. *)
val ready : t -> bool

(** [after_tick tower ~fired] advances the attack cooldown. *)
val after_tick : t -> fired:bool -> t