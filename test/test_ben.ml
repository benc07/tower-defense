open OUnit2
open Game_types

let pos x y = { x; y }

let test_tower_initialization _ =
  let tower = Tower.create (pos 3 3) in

  assert_equal (pos 3 3) tower.Tower.position;
  assert_equal 2.5 tower.Tower.range;
  assert_equal 10 tower.Tower.damage;
  assert_equal 20 tower.Tower.cost;
  assert_equal 20 Tower.cost

let test_enemy_at_tower _ =
  let tower = Tower.create (pos 3 3) in

  assert_bool "same tile is in range"
    (Tower.in_range tower (pos 3 3))

let test_inside_range _ =
  let tower = Tower.create (pos 3 3) in

  (* Distance = sqrt(1^2 + 2^2) = sqrt(5). *)
  assert_bool "enemy within range"
    (Tower.in_range tower (pos 4 5))

let test_outside_range _ =
  let tower = Tower.create (pos 3 3) in

  (* Distance = sqrt(2^2 + 2^2) = sqrt(8),
     which exceeds the tower's 2.5 range. *)
  assert_bool "enemy outside range"
    (not (Tower.in_range tower (pos 5 5)))

let test_exact_range_boundary _ =
  (* Use a custom tower range of 5 to test
     the 3-4-5 right triangle exactly. *)
  let tower =
    { (Tower.create (pos 0 0)) with
      range = 5.0 }
  in

  assert_bool "distance 5 is in range"
    (Tower.in_range tower (pos 3 4))

let test_just_outside_boundary _ =
  let tower =
    { (Tower.create (pos 0 0)) with
      range = 5.0 }
  in

  (* Distance = sqrt(26), greater than 5. *)
  assert_bool "distance greater than 5"
    (not (Tower.in_range tower (pos 1 5)))

let test_range_symmetry _ =
  let tower1 = Tower.create (pos 1 2) in
  let tower2 = Tower.create (pos 3 4) in

  assert_equal
    (Tower.in_range tower1 (pos 3 4))
    (Tower.in_range tower2 (pos 1 2))

let test_attack_damage _ =
  let tower = Tower.create (pos 3 3) in
  let enemy = Enemy.create 1 in

  let damaged = Tower.attack tower enemy in

  assert_equal 20 damaged.Enemy.health;
  assert_equal 30 enemy.Enemy.health

let test_repeated_attacks _ =
  let tower = Tower.create (pos 3 3) in
  let enemy = Enemy.create 1 in

  let after_one = Tower.attack tower enemy in
  let after_two = Tower.attack tower after_one in
  let after_three = Tower.attack tower after_two in

  assert_equal 20 after_one.Enemy.health;
  assert_equal 10 after_two.Enemy.health;
  assert_equal 0 after_three.Enemy.health;

  assert_bool "enemy dies after three attacks"
    (Enemy.is_dead after_three)

let test_attack_overkill _ =
  let tower = Tower.create (pos 3 3) in

  let enemy =
    Enemy.take_damage (Enemy.create 1) 25
  in

  let result = Tower.attack tower enemy in

  assert_equal 0 result.Enemy.health;
  assert_bool "enemy dead" (Enemy.is_dead result)

(** [test_kinds] verifies all kinds have intentionally different roles. *)
let test_kinds _ =
  assert_equal 35 (Tower.price Tower.Sniper);
  assert_equal 25 (Tower.price Tower.Rapid);
  assert_equal 22 (Tower.base_damage Tower.Sniper);
  assert_equal 6 (Tower.base_damage Tower.Rapid);
  assert_equal 3 (Tower.attack_interval Tower.Sniper)

(** [test_upgrades] checks costs, bonuses and maximum level. *)
let test_upgrades _ =
  let tower = Tower.create (pos 1 1) in
  assert_equal 25 (Tower.upgrade_cost tower);
  let second = match Tower.upgrade tower with
    | Ok tower -> tower
    | Error e -> assert_failure e
  in
  assert_equal 2 second.Tower.level;
  assert_equal 15 second.Tower.damage;
  let third = match Tower.upgrade second with
    | Ok tower -> tower
    | Error e -> assert_failure e
  in
  assert_equal 3 third.Tower.level;
  assert_bool "max level" (Result.is_error (Tower.upgrade third))

(** [test_cooldown] verifies sniper fires once per three ticks. *)
let test_cooldown _ =
  let tower = Tower.create_kind Tower.Sniper (pos 1 1) in
  let fired = Tower.after_tick tower ~fired:true in
  assert_equal 2 fired.Tower.cooldown;
  let one = Tower.after_tick fired ~fired:false in
  assert_equal 1 one.Tower.cooldown;
  assert_bool "not ready" (not (Tower.ready one));
  assert_bool "ready after recovery"
    (Tower.ready (Tower.after_tick one ~fired:false))

    (** [test_enemy_kinds] checks tank speed and runner health. *)
let test_enemy_kinds _ =
  let route = [pos 0 0; pos 1 0; pos 2 0] in
  let tank = Enemy.spawn 1 Enemy.Tank route in
  let after_one = Enemy.move tank ~path_length:3 in
  assert_equal 0 after_one.Enemy.path_index;
  assert_equal 1 (Enemy.move after_one ~path_length:3).Enemy.path_index;
  assert_equal 18 (Enemy.max_health Enemy.Runner);
  assert_equal 25 (Enemy.bounty Enemy.Tank)

(** [test_special_kinds] checks the distinctive new weapons and enemy rules. *)
let test_special_kinds _ =
  let route = [pos 0 0; pos 1 0; pos 2 0; pos 3 0] in
  let shield = Enemy.spawn 0 Enemy.Shield route in
  assert_equal 49 (Enemy.take_damage shield 10).Enemy.health;
  assert_equal 54 (Enemy.take_damage shield 1).Enemy.health;
  assert_equal 55 (Enemy.take_damage shield 0).Enemy.health;
  let rapid = Tower.create_kind Tower.Rapid (pos 0 0) in
  assert_equal 18 (Tower.attack rapid (Enemy.create 1)).Enemy.health;
  assert_equal 51 (Tower.attack rapid shield).Enemy.health;
  let runner = Enemy.spawn 2 Enemy.Runner route in
  assert_equal 2 (Enemy.move runner ~path_length:4).Enemy.path_index;
  let titan = Enemy.spawn 3 Enemy.Titan route in
  assert_equal 240 titan.Enemy.health;
  let titan = Enemy.move titan ~path_length:4 in
  let titan = Enemy.move titan ~path_length:4 in
  assert_equal 0 titan.Enemy.path_index;
  assert_equal 1 (Enemy.move titan ~path_length:4).Enemy.path_index;
  assert_equal 45 (Tower.price Tower.Mortar);
  assert_equal 50 (Tower.price Tower.Tesla)
let suite =
  "Tower and Combat Tests" >::: [
    "tower initialization" >:: test_tower_initialization;
    "enemy at tower" >:: test_enemy_at_tower;
    "inside range" >:: test_inside_range;
    "outside range" >:: test_outside_range;
    "exact boundary" >:: test_exact_range_boundary;
    "outside boundary" >:: test_just_outside_boundary;
    "range symmetry" >:: test_range_symmetry;
    "attack damage" >:: test_attack_damage;
    "repeated attacks" >:: test_repeated_attacks;
    "attack overkill" >:: test_attack_overkill;
    "tower types" >:: test_kinds;
    "tower upgrades" >:: test_upgrades;
    "tower cooldown" >:: test_cooldown;
    "enemy types" >:: test_enemy_kinds;
    "special combat" >:: test_special_kinds;
  ]

let () = run_test_tt_main suite
