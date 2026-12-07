open OUnit2
open Game_types

(** [unwrap result] extracts a successful result or fails. *)
let unwrap = function
  | Ok v -> v
  | Error e -> assert_failure e

(** [p x y] builds a grid coordinate. *)
let p x y = { x; y }

(** [test_commands] verifies added game controls and rejection of typos. *)
let test_commands _ =
  assert_equal
    (Ok (Terminal_ui.Build (Tower.Sniper, p 2 3)))
    (Terminal_ui.parse_command "build sniper 2 3");
  assert_equal
    (Ok (Terminal_ui.Upgrade (p 1 2)))
    (Terminal_ui.parse_command "upgrade 1 2");
  assert_equal
    (Ok (Terminal_ui.Target (p 1 2, Tower.Strongest)))
    (Terminal_ui.parse_command "target 1 2 strongest");
  assert_equal (Ok (Terminal_ui.Steps 10))
    (Terminal_ui.parse_command "steps 10");
  assert_equal
    (Ok (Terminal_ui.Build (Tower.Mortar, p 2 3)))
    (Terminal_ui.parse_command "build mortar 2 3");
  assert_equal
    (Ok (Terminal_ui.Build (Tower.Tesla, p 2 3)))
    (Terminal_ui.parse_command "build tesla 2 3");
  assert_equal
    (Ok (Terminal_ui.Sell (p 1 2)))
    (Terminal_ui.parse_command "sell 1 2");
  assert_bool "invalid kind"
    (Result.is_error (Terminal_ui.parse_command "build laser 1 1"));
  assert_bool "invalid count"
    (Result.is_error (Terminal_ui.parse_command "steps -1"))

(** [test_display] ensures rendering shows initial spawn and placed tower. *)
let test_display _ =
  let map = unwrap (Parser.parse_string "S##B\n.TT.\n") in
  let game = unwrap (Game.create map) in
  let before = Terminal_ui.render game in
  assert_bool "enemy visible" (String.contains before 'E');
  let after = unwrap (Game.place_tower game (p 1 1)) in
  assert_bool "cannon visible" (String.contains (Terminal_ui.render after) 'C');
  assert_equal before (Terminal_ui.render game)

(** [test_upgrade_controls] checks economy and mode changes through Game. *)
let test_upgrade_controls _ =
  let map = unwrap (Parser.parse_string "S##B\n.TT.\n") in
  let game = unwrap (Game.create map) in
  let game = unwrap (Game.place_tower game (p 1 1)) in
  let game = unwrap (Game.upgrade_tower game (p 1 1)) in
  assert_equal 55 (Game.gold game);
  let updated = unwrap (Game.set_targeting game (p 1 1) Tower.Strongest) in
  let tower = List.hd (Game.towers updated) in
  assert_equal Tower.Strongest tower.Tower.targeting;
  assert_equal 55 (Game.gold updated)

(** Test suite for terminal commands and state/UI integration. *)
let suite =
  "interface"
  >::: [
         "commands" >:: test_commands;
         "display" >:: test_display;
         "controls" >:: test_upgrade_controls;
       ]

(* Main test driver. *)
let () = run_test_tt_main suite
