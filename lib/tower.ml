open Game_types

type kind = Cannon | Sniper | Rapid | Mortar | Tesla

type t = {
  position : position;
  range : float;
  damage : int;
  cost : int;
  kind : kind;
  level : int;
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

(** [create_kind kind position] constructs a level-one tower at [position]. *)
let create_kind kind position =
  { position; range = base_range kind; damage = base_damage kind;
    cost = price kind; kind; level = 1 }

(** [create position] constructs a basic cannon. *)
let create position = create_kind Cannon position

let in_range tower p =
  let dx = float_of_int (tower.position.x - p.x) in
  let dy = float_of_int (tower.position.y - p.y) in
  dx *. dx +. dy *. dy <= tower.range *. tower.range

let attack tower enemy =
  Enemy.take_damage enemy tower.damage