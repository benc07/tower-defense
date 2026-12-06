open Game_types

type kind = Cannon | Sniper | Rapid | Mortar | Tesla

type targeting = First | Last | Strongest

type t = {
  position : position; range : float; damage : int; cost : int;
  kind : kind; level : int; targeting : targeting; cooldown : int;
}

(** [cost] is the basic cannon's price, retained for MS2 compatibility. *)
let cost = 20

(** [name kind] is its display name. *)
let name = function Cannon -> "Cannon" | Sniper -> "Sniper" | Rapid -> "Rapid" | Mortar -> "Mortar" | Tesla -> "Tesla"

(** [price kind] is the construction cost of a tower kind. *)
let price = function Cannon -> 20 | Sniper -> 35 | Rapid -> 25 | Mortar -> 45 | Tesla -> 50

(** [base_damage kind] is a level-one tower's damage. *)
let base_damage = function Cannon -> 10 | Sniper -> 22 | Rapid -> 6 | Mortar -> 18 | Tesla -> 14

(** [base_range kind] is a level-one tower's range in tiles. *)
let base_range = function Cannon -> 2.5 | Sniper -> 4.2 | Rapid -> 2.1 | Mortar -> 3.3 | Tesla -> 2.8

(** [attack_interval kind] is the number of ticks between attacks. *)
let attack_interval = function Cannon -> 1 | Sniper -> 3 | Rapid -> 1 | Mortar -> 3 | Tesla -> 2

(** [upgrade_cost tower] is the gold required to raise its level by one. *)
let upgrade_cost tower = 15 * tower.level + (price tower.kind / 2)

(** [refund tower] is half the total gold invested in the tower and upgrades. *)
let refund tower =
  let total = price tower.kind in
  let total = if tower.level >= 2 then total + 15 + price tower.kind / 2 else total in
  let total = if tower.level >= 3 then total + 30 + price tower.kind / 2 else total in
  total / 2

(** [create_kind kind position] constructs a level-one tower at [position]. *)
let create_kind kind position =
  { position; range = base_range kind; damage = base_damage kind;
    cost = price kind; kind; level = 1; targeting = First; cooldown = 0 }

(** [create position] constructs a basic cannon. *)
let create position = create_kind Cannon position

(** [in_range tower p] checks Euclidean distance to [p]. *)
let in_range tower p =
  let dx = float_of_int (tower.position.x - p.x) in
  let dy = float_of_int (tower.position.y - p.y) in
  dx *. dx +. dy *. dy <= tower.range *. tower.range

(** [attack tower enemy] applies a shot to the given enemy (two hits for Rapid). *)
let attack tower enemy =
  let damaged = Enemy.take_damage enemy tower.damage in
  if tower.kind = Rapid then Enemy.take_damage damaged tower.damage else damaged

(** [upgrade tower] adds damage and range, unless it is already level three. *)
let upgrade tower =
  if tower.level >= 3 then Error "Tower is already at maximum level"
  else Ok { tower with level = tower.level + 1;
                       damage = tower.damage + base_damage tower.kind / 2;
                       range = tower.range +. 0.4 }

(** [set_targeting tower targeting] chooses how the tower prioritizes targets. *)
let set_targeting tower targeting = { tower with targeting }

(** [ready tower] holds when the tower may fire now. *)
let ready tower = tower.cooldown = 0

(** [after_tick tower ~fired] updates the cooldown after one combat tick. *)
let after_tick tower ~fired =
  if fired then { tower with cooldown = attack_interval tower.kind - 1 }
  else { tower with cooldown = max 0 (tower.cooldown - 1) }