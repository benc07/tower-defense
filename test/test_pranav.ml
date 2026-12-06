open OUnit2
open Game_types

(** [unwrap result] extracts a successful result or fails the test. *)
let unwrap = function Ok value -> value | Error message -> assert_failure message

(** [pos x y] constructs a board position. *)
let pos x y = { x; y }

(** [fresh ()] builds the original five-row MS2 demo level. *)
let fresh () =
  unwrap (Game.create (unwrap (Parser.parse_string
    "..........\nS######B..\n..........\n..TT..TT..\n..........\n")))

(** [advance count game] applies exactly [count] simulation ticks. *)
let rec advance count game =
  if count <= 0 then game else advance (count - 1) (Game.next_tick game)

(** [test_initial] checks baseline resources and enemy creation. *)
let test_initial _ =
  let game = fresh () in
  assert_equal 100 (Game.gold game);
  assert_equal 5 (Game.lives game);
  assert_equal 1 (List.length (Game.enemies game));
  assert_equal 0 (Game.tick game)

(** [test_death_and_reward] checks kill credit against hand-computed damage. *)
let test_death_and_reward _ =
  let game = unwrap (Game.place_tower (fresh ()) (pos 3 3)) in
  let game = advance 4 game in
  assert_equal 90 (Game.gold game);
  assert_equal [] (Game.enemies game);
  assert_equal 5 (Game.lives game);
  let game = advance 4 game in
  assert_equal 90 (Game.gold game)

(** [test_arrival] checks a missed grunt costs exactly one life. *)
let test_arrival _ =
  let game = advance 7 (fresh ()) in
  assert_equal 4 (Game.lives game);
  assert_equal [] (Game.enemies game);
  assert_equal 4 (Game.lives (advance 3 game))

(** [test_waves] checks each future wave is scheduled, not spawned early. *)
let test_waves _ =
  let game = advance 11 (fresh ()) in
  assert_equal [] (Game.enemies game);
  assert_equal (Some 12) (Game.next_spawn game);
  let game = Game.next_tick game in
  assert_equal 1 (List.length (Game.enemies game));
  assert_equal 1 (Game.wave game);
  let game = advance 24 game in
  assert_equal 2 (Game.wave game)

(** [test_immutable_and_illegal] checks rejection does not mutate state. *)
let test_immutable_and_illegal _ =
  let before = fresh () in
  let after = unwrap (Game.place_tower before (pos 3 3)) in
  assert_equal 100 (Game.gold before);
  assert_equal 80 (Game.gold after);
  assert_bool "duplicate position" (Result.is_error
    (Game.place_tower after (pos 3 3)));
  assert_equal 80 (Game.gold after)

(** [test_save_roundtrip] checks live enemies, resources and towers persist. *)
let test_save_roundtrip _ =
  let before = fresh ()
    |> fun game -> unwrap (Game.place_tower_kind game Tower.Sniper (pos 3 3))
    |> advance 2 in
  let after = unwrap (Game.import (Game.export before)) in
  assert_equal (Game.gold before) (Game.gold after);
  assert_equal (Game.tick before) (Game.tick after);
  assert_equal (Game.lives before) (Game.lives after);
  assert_equal (List.length (Game.towers before)) (List.length (Game.towers after));
  assert_equal (List.map (Game.enemy_position before) (Game.enemies before))
    (List.map (Game.enemy_position after) (Game.enemies after))

(** [test_invalid_saves] rejects corrupt, outdated and inconsistent saves. *)
let test_invalid_saves _ =
  assert_bool "garbage" (Result.is_error (Game.import "garbage"));
  assert_bool "truncated" (Result.is_error (Game.import "TD4\nMAP 2\nS#B\n"));
  let valid = Game.export (fresh ()) in
  assert_bool "wrong version" (Result.is_error
    (Game.import ("OTHER" ^ String.sub valid 3 (String.length valid - 3))))

(** [test_full_game] reaches a terminal state on a map without build tiles. *)
let test_full_game _ =
  let game = unwrap (Game.create (unwrap (Parser.parse_string "SB\n"))) in
  let game = advance 150 game in
  assert_bool "must either win or lose" (Game.status game <> Game.Running);
  assert_bool "cannot lose more than five lives" (Game.lives game >= 0);
  assert_equal (Game.tick game) (Game.tick (Game.next_tick game))

(** [combat_fixture tower_lines enemies] restores a controlled tick-12 game.
    Two grunts stand on a straight corridor; after moving, they occupy x=3,4.
    This permits exact expected damage independent of the combat implementation. *)
let combat_fixture tower_lines enemies =
  let text = String.concat "\n" (["TD4"; "MAP 2"; "S#######B"; ".TTTTTTT.";
    "STATE 100 5 12 2"; Printf.sprintf "TOWERS %d" (List.length tower_lines)]
    @ tower_lines @ ["ENEMIES 2"] @ enemies @ ["END"; ""]) in
  unwrap (Game.import text)

(** [test_area_damage] checks primary, splash, and chain damage separately. *)
let test_area_damage _ =
  let enemies = ["E 0 0 30 2 0 0 0"; "E 1 0 30 3 0 0 0"] in
  let mortar = combat_fixture ["T 2 1 3 1 0 0"] enemies |> Game.next_tick in
  assert_equal [21; 12] (List.map (fun e -> e.Enemy.health) (Game.enemies mortar));
  assert_equal 2 (List.length (Game.shots mortar));
  let tesla = combat_fixture ["T 2 1 4 1 0 0"] enemies |> Game.next_tick in
  assert_equal [23; 16] (List.map (fun e -> e.Enemy.health) (Game.enemies tesla));
  assert_equal 2 (List.length (Game.shots tesla))

(** [test_priorities] confirms first and last choose opposite ends of a route. *)
let test_priorities _ =
  let enemies = ["E 0 0 30 2 0 0 0"; "E 1 0 20 3 0 0 0"] in
  let first = combat_fixture ["T 3 1 0 1 0 0"] enemies |> Game.next_tick in
  let last = combat_fixture ["T 3 1 0 1 1 0"] enemies |> Game.next_tick in
  let strongest = combat_fixture ["T 3 1 0 1 2 0"] enemies |> Game.next_tick in
  let health game = List.map (fun e -> e.Enemy.health) (Game.enemies game) in
  assert_equal [30; 10] (health first);
  assert_equal [20; 20] (health last);
  assert_equal [20; 20] (health strongest)

(** [test_no_overkill] ensures two towers can kill two targets on one tick. *)
let test_no_overkill _ =
  let game = combat_fixture ["T 3 1 0 1 0 0"; "T 4 1 0 1 0 0"]
    ["E 0 0 10 2 0 0 0"; "E 1 0 10 3 0 0 0"] |> Game.next_tick in
  assert_equal [] (Game.enemies game);
  assert_equal 120 (Game.gold game);
  assert_equal 2 (List.length (Game.shots game));
  assert_equal 120 (Game.gold (Game.next_tick game))

(** [test_sell] checks the refund includes upgrades and routes reopen. *)
let test_sell _ =
  let game = unwrap (Game.create (unwrap (Parser.parse_string "STB\nTTT\n"))) in
  let p = pos 1 0 in
  let game = unwrap (Game.place_tower game p) in
  let game = unwrap (Game.upgrade_tower game p) in
  assert_equal 55 (Game.gold game);
  assert_equal 5 (List.length (Game.path game));
  let game = unwrap (Game.sell_tower game p) in
  assert_equal 77 (Game.gold game);
  assert_equal 3 (List.length (Game.path game));
  assert_equal [] (Game.towers game);
  assert_bool "cannot sell twice" (Result.is_error (Game.sell_tower game p))

(** [test_victory] verifies a final boss kill triggers victory and freezes state. *)
let test_victory _ =
  let game = unwrap (Game.import (String.concat "\n" ["TD4"; "MAP 2";
    "S####B"; ".TTTT."; "STATE 50 3 160 24"; "TOWERS 1";
    "T 2 1 0 1 0 0"; "ENEMIES 1"; "E 23 4 10 2 0 0 0"; "END"; ""])) in
  let game = Game.next_tick game in
  assert_bool "victory" (Game.won game);
  assert_equal 115 (Game.gold game);
  assert_equal 3 (Game.lives game);
  assert_equal 161 (Game.tick (Game.next_tick game));
  assert_bool "victory survives save" (Game.won (unwrap (Game.import (Game.export game))))

(** [test_save_continuation] checks resumed gameplay matches original evolution. *)
let test_save_continuation _ =
  let game = unwrap (Game.place_tower_kind (fresh ()) Tower.Tesla (pos 3 3)) |> advance 2 in
  let loaded = unwrap (Game.import (Game.export game)) in
  assert_equal (Game.export game) (Game.export loaded);
  assert_equal (Game.export (advance 40 game)) (Game.export (advance 40 loaded))

(** [test_file_save] checks actual disk I/O and the missing-file error. *)
let test_file_save _ =
  let filename = Filename.temp_file "bastion-test-" ".save" in
  Fun.protect ~finally:(fun () -> if Sys.file_exists filename then Sys.remove filename)
    (fun () ->
      let game = fresh () |> advance 2 in
      assert_equal (Ok ()) (Save.save filename game);
      let loaded = unwrap (Save.load filename) in
      assert_equal (Game.export game) (Game.export loaded);
      Sys.remove filename;
      assert_bool "missing file" (Result.is_error (Save.load filename)))

(** [test_campaign] completes the classic map with a reproducible strategy.
    Construction times were calculated using a separate model of the rules. *)
let test_campaign _ =
  let terrain = String.concat "\n" ["................";
    ".TTTTTTTTTTTTTT."; "S####TTTTTTTTTT."; ".TTT#TTT..TTTTT.";
    ".TTT#TTT..TTTTT."; ".TTT#####TTTTTT."; ".TTTTTTT#TTTTTT.";
    ".TTTTTTT#######B"; ".TTTTTTTTTTTTTT."; "................"] in
  let game = unwrap (Game.create (unwrap (Parser.parse_string terrain))) in
  let actions = [0,3,3; 0,5,3; 0,3,4; 0,5,4; 0,6,4;
    14,6,6; 42,7,6; 50,9,6; 79,10,6; 86,11,6; 87,12,6;
    94,13,6; 110,14,6; 115,13,8; 118,14,8; 123,12,8;
    126,11,8; 148,10,8; 153,9,8] in
  let rec play game =
    if Game.tick game >= 250 || Game.status game <> Game.Running then game
    else
      let game = List.fold_left (fun state (at,x,y) ->
        if Game.tick state = at then unwrap (Game.place_tower state (pos x y)) else state)
        game actions in
      play (Game.next_tick game) in
  let result = play game in
  assert_bool "complete campaign victory" (Game.won result);
  assert_equal 5 (Game.lives result);
  assert_equal 24 (Game.defeated result);
  assert_equal 181 (Game.gold result)

(** [test_difficulty] verifies actual scaled health, resources and reward. *)
let test_difficulty _ =
  let map = Game.map (fresh ()) in
  let hard = unwrap (Game.create_with_difficulty Game.Hard map) in
  assert_equal 65 (Game.gold hard);
  assert_equal 3 (Game.lives hard);
  assert_equal 60 (List.hd (Game.enemies hard)).Enemy.health;
  assert_equal 7 (Game.enemy_reward hard Enemy.Grunt);
  let medium = unwrap (Game.create_with_difficulty Game.Medium map) in
  assert_equal 80 (Game.gold medium);
  assert_equal 45 (List.hd (Game.enemies medium)).Enemy.health;
  let restored = unwrap (Game.import (Game.export hard)) in
  assert_equal Game.Hard (Game.difficulty restored);
  assert_equal (Game.export hard) (Game.export restored)

(** [test_endless] confirms victory continuation, escalation and persistence. *)
let test_endless _ =
  let won = unwrap (Game.import (String.concat "\n" ["TD4"; "MAP 1";
    "S####B"; "STATE 50 3 161 24"; "TOWERS 0"; "ENEMIES 0"; "END"; ""])) in
  assert_bool "won fixture" (Game.won won);
  assert_bool "cannot start early" (Result.is_error (Game.continue_endless (fresh ())));
  let endless = unwrap (Game.continue_endless won) in
  assert_equal 50 (Game.gold endless);
  assert_equal 3 (Game.lives endless);
  assert_equal 6 (Game.wave endless);
  let next = Game.next_tick endless in
  assert_equal 336 (List.hd (Game.enemies next)).Enemy.health;
  assert_bool "endless persists" (Game.endless (unwrap (Game.import (Game.export next))));
  assert_equal (Game.export next) (Game.export (unwrap (Game.import (Game.export next))));
  assert_bool "eventual defeat" (Game.lost (advance 100 next))

(** [suite] groups game-state integration regressions. *)
let suite = "game and release" >::: [
  "initial" >:: test_initial;
  "death reward" >:: test_death_and_reward;
  "arrival" >:: test_arrival;
  "waves" >:: test_waves;
  "immutable" >:: test_immutable_and_illegal;
  "roundtrip" >:: test_save_roundtrip;
  "corrupted saves" >:: test_invalid_saves;
  "terminal state" >:: test_full_game;
  "area damage" >:: test_area_damage;
  "priorities" >:: test_priorities;
  "no overkill" >:: test_no_overkill;
  "sell" >:: test_sell;
  "victory" >:: test_victory;
  "save continuation" >:: test_save_continuation;
  "file save" >:: test_file_save;
  "full campaign" >:: test_campaign;
  "difficulty" >:: test_difficulty;
  "endless" >:: test_endless;
]

(* Main test driver. *)
let () = run_test_tt_main suite
