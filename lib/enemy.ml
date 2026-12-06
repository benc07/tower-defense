open Game_types

type kind = Grunt | Runner | Tank | Shield | Titan

type t = {
  id : int; health : int; path_index : int;
  initial_health : int; kind : kind; route : position list; move_clock : int;
}

(** [reward] is the reward for defeating an ordinary grunt. *)
let reward = 10

(** [name kind] is the display name of an enemy kind. *)
let name = function Grunt -> "Grunt" | Runner -> "Runner" | Tank -> "Tank" | Shield -> "Shield" | Titan -> "Titan"

(** [max_health kind] is the initial health of an enemy kind. *)
let max_health = function Grunt -> 30 | Runner -> 18 | Tank -> 80 | Shield -> 55 | Titan -> 240

(** [bounty kind] is the gold awarded for defeating that enemy. *)
let bounty = function Grunt -> 10 | Runner -> 8 | Tank -> 25 | Shield -> 20 | Titan -> 65

(** [interval kind] is the number of ticks between moves. *)
let interval = function Grunt -> 1 | Runner -> 1 | Tank -> 2 | Shield -> 2 | Titan -> 3

(** [create id] constructs an MS2-compatible grunt at path index zero. *)
let create id =
  { id; health = max_health Grunt; path_index = 0;
    initial_health = max_health Grunt; kind = Grunt; route = []; move_clock = 0 }

(** [spawn id kind route] creates an enemy starting on the given nonempty route. *)
let spawn id kind route =
  { id; health = max_health kind; initial_health = max_health kind; path_index = 0; kind; route; move_clock = 0 }

(** [spawn_with_health id kind route health] creates a scaled enemy. *)
let spawn_with_health id kind route health =
  { (spawn id kind route) with health; initial_health = health }

(** [position enemy] is its location, or None if the route is unspecified. *)
let position enemy = List.nth_opt enemy.route enemy.path_index

(** [reroute enemy route] replaces its remaining route, preserving its health
    and movement timer. [route] starts at the enemy's current position. *)
let reroute enemy route = { enemy with route; path_index = 0 }

(** [move enemy ~path_length] advances its path index according to its speed.
    The older path_length argument is supported for MS2 compatibility. *)
let move enemy ~path_length =
  if path_length <= 0 then enemy
  else
    let new_clock = enemy.move_clock + 1 in
    if new_clock < interval enemy.kind then { enemy with move_clock = new_clock }
    else { enemy with path_index = min (path_length - 1) (enemy.path_index + (if enemy.kind = Runner then 2 else 1));
                      move_clock = 0 }

(** [take_damage enemy damage] applies nonnegative damage, subtracting four armor from Shield hits
    (minimum one for positive damage), and clamps health at zero. *)
let take_damage enemy damage =
  let damage = max 0 damage in
  let damage = if enemy.kind = Shield && damage > 0 then max 1 (damage - 4) else damage in
  { enemy with health = max 0 (enemy.health - damage) }

(** [is_dead enemy] holds when its health is zero. *)
let is_dead enemy = enemy.health <= 0

(** [reached_base enemy ~path_length] holds if it has reached the route end. *)
let reached_base enemy ~path_length =
  path_length > 0 && enemy.path_index >= path_length - 1
