open OUnit2
open Game_types

(** [unwrap result] extracts a successful result for a test. *)
let unwrap = function Ok v -> v | Error e -> assert_failure e

(** [p x y] constructs a coordinate. *)
let p x y = { x; y }

(** [test_validation] ensures malformed and disconnected terrain is rejected. *)
let test_validation _ =
  List.iter (fun source -> assert_bool source (Result.is_error (Parser.parse_string source)))
    [""; "...\n"; "S#\n"; "B#\n"; "SSB\n"; "SBB\n";
     "S?B\n"; "SB\n...\n"; "S.B\n"]

(** [test_crlf] confirms maps written with Windows line endings parse normally. *)
let test_crlf _ =
  let map = unwrap (Parser.parse_string "S#B\r\nTTT\r\n") in
  assert_equal 3 (Map.width map);
  assert_equal 2 (Map.height map)

(** [test_shortest_route] checks BFS's route length and endpoints. *)
let test_shortest_route _ =
  let map = unwrap (Parser.parse_string "S##B\nTTTT\n") in
  let route = match Pathfinding.find_path map with Some r -> r | None -> assert_failure "missing route" in
  assert_equal 4 (List.length route);
  assert_equal (p 0 0) (List.hd route);
  assert_equal (p 3 0) (List.hd (List.rev route))

(** [test_rerouting] tests a tower on a traversable T tile with alternate path. *)
let test_rerouting _ =
  let map = unwrap (Parser.parse_string "STB\nTTT\n") in
  let game = unwrap (Game.create map) in
  let rerouted = unwrap (Game.place_tower game (p 1 0)) in
  assert_equal 5 (List.length (Game.path rerouted));
  assert_bool "route does not cross tower"
    (not (List.exists (equal_position (p 1 0)) (Game.path rerouted)));
  assert_bool "second tower would cut all routes"
    (Result.is_error (Game.place_tower rerouted (p 0 1)))

(** [test_single_corridor] rejects the only available bottleneck. *)
let test_single_corridor _ =
  let game = unwrap (Game.create (unwrap (Parser.parse_string "STB\n"))) in
  assert_bool "cannot block unique path"
    (Result.is_error (Game.place_tower game (p 1 0)))

(** [test_enemy_route] checks existing enemies reroute after placement. *)
let test_enemy_route _ =
  let game = unwrap (Game.create (unwrap (Parser.parse_string "STB\nTTT\n"))) in
  let game = unwrap (Game.place_tower game (p 1 0)) in
  let enemy = List.hd (Game.enemies game) in
  assert_equal (p 0 0) (Game.enemy_position game enemy);
  assert_equal (p 0 1) (Game.enemy_position (Game.next_tick game)
    (List.hd (Game.enemies (Game.next_tick game))))

(** Test suite for map, BFS, and placement connectivity. *)
let suite = "terrain and routes" >::: [
  "validation" >:: test_validation;
  "windows line endings" >:: test_crlf;
  "shortest" >:: test_shortest_route;
  "reroute" >:: test_rerouting;
  "single corridor" >:: test_single_corridor;
  "enemy reroute" >:: test_enemy_route;
]

(* Main test driver. *)
let () = run_test_tt_main suite
