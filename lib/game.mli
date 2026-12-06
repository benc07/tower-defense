(** Pure, deterministic simulation with scheduled waves and tower combat. *)
type t
type status = Running | Won | Lost

(** A visual combat event from the latest simulation tick. *)
type shot = { origin : Game_types.position; destination : Game_types.position; weapon : Tower.kind }

(** [create map] creates a fresh game or rejects a disconnected map. *)
val create : Map.t -> (t, string) result

(** [map game] is the terrain. *)
val map : t -> Map.t

(** [path game] is the spawn-to-base path for new enemies. *)
val path : t -> Game_types.position list

(** [enemies game] is the current list of active enemies. *)
val enemies : t -> Enemy.t list

(** [towers game] is the list of placed towers. *)
val towers : t -> Tower.t list

(** [gold game] is remaining gold. *)
val gold : t -> int

(** [lives game] is remaining base health. *)
val lives : t -> int

(** [tick game] is the elapsed simulation tick count. *)
val tick : t -> int

(** [status game] reports whether gameplay is active, won, or lost. *)
val status : t -> status

(** [shots game] is the list of actual damage events from the latest tick. *)
val shots : t -> shot list

(** [lost game] holds when lives reach zero. *)
val lost : t -> bool

(** [won game] holds when all enemies in all waves are resolved. *)
val won : t -> bool

(** [wave game] is the current wave number. *)
val wave : t -> int

(** [total_waves] is the number of waves. *)
val total_waves : int

(** [next_spawn game] is the next spawn time if enemies remain scheduled. *)
val next_spawn : t -> int option

(** [enemy_position game enemy] locates an active enemy. *)
val enemy_position : t -> Enemy.t -> Game_types.position

(** [place_tower game position] places a default cannon if allowed. *)
val place_tower : t -> Game_types.position -> (t, string) result

(** [place_tower_kind game kind position] purchases a particular defense,
    rejecting path-blocking or unaffordable placements. *)
val place_tower_kind : t -> Tower.kind -> Game_types.position -> (t, string) result

(** [upgrade_tower game position] purchases an upgrade (maximum level three). *)
val upgrade_tower : t -> Game_types.position -> (t, string) result

(** [set_targeting game position mode] changes the tower's target priority. *)
val set_targeting : t -> Game_types.position -> Tower.targeting -> (t, string) result

(** [sell_tower game position] removes a tower, refunds half its investment,
    and recalculates routes. *)
val sell_tower : t -> Game_types.position -> (t, string) result

(** [next_tick game] advances one simulation step; terminal states are fixed. *)
val next_tick : t -> t

(** [export game] serializes a complete game to a versioned text format. *)
val export : t -> string

(** [import text] validates and restores a game, or returns an error. *)
val import : string -> (t, string) result

type difficulty = Easy | Medium | Hard

(** [create_with_difficulty difficulty map] creates a campaign with scaled resources. *)
val create_with_difficulty : difficulty -> Map.t -> (t, string) result

(** [difficulty game] is its configured difficulty. *)
val difficulty : t -> difficulty

(** [difficulty_name difficulty] is its label. *)
val difficulty_name : difficulty -> string

(** [starting_gold difficulty] is the initial budget. *)
val starting_gold : difficulty -> int

(** [starting_lives difficulty] is initial base health. *)
val starting_lives : difficulty -> int

(** [health_percent difficulty] is the enemy health percentage. *)
val health_percent : difficulty -> int

(** [reward_percent difficulty] is the reward percentage. *)
val reward_percent : difficulty -> int

(** [tick_seconds difficulty] is the time between simulation ticks. *)
val tick_seconds : difficulty -> float

(** [endless game] reports whether the game is in endless mode. *)
val endless : t -> bool

(** [continue_endless game] resumes a won campaign. *)
val continue_endless : t -> (t, string) result

(** [enemy_health game kind] is health of a new enemy at the current wave. *)
val enemy_health : t -> Enemy.kind -> int

(** [enemy_reward game kind] is the gold for defeating the enemy. *)
val enemy_reward : t -> Enemy.kind -> int

(** [defeated game] counts enemies killed by towers. *)
val defeated : t -> int
