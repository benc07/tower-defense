open Game_types

type status = Running | Won | Lost
type difficulty = Easy | Medium | Hard

type shot = { origin : position; destination : position; weapon : Tower.kind }

type t = {
  map : Map.t;
  path : position list;
  enemies : Enemy.t list;
  towers : Tower.t list;
  gold : int;
  lives : int;
  tick : int;
  next_enemy_id : int;
  status : status;
  shots : shot list;
  difficulty : difficulty;
  endless_start : int option;
  defeated : int;
}

(* Fixed, documented spawn schedule makes gameplay reproducible and testable.
   Five increasingly difficult waves, including armored enemies and a final boss. *)
let schedule = [
  (0, Enemy.Grunt); (12, Enemy.Grunt); (16, Enemy.Grunt);
  (36, Enemy.Runner); (40, Enemy.Grunt); (44, Enemy.Runner);
  (48, Enemy.Grunt); (72, Enemy.Tank); (76, Enemy.Runner);
  (80, Enemy.Tank); (84, Enemy.Runner); (88, Enemy.Tank);
  (108, Enemy.Shield); (109, Enemy.Runner); (110, Enemy.Shield);
  (117, Enemy.Tank); (118, Enemy.Shield); (119, Enemy.Runner);
  (144, Enemy.Titan); (145, Enemy.Shield); (146, Enemy.Tank);
  (147, Enemy.Runner); (156, Enemy.Shield); (160, Enemy.Titan);
]

(** [map game] is the immutable terrain of the game. *)
let map game = game.map

(** [path game] is the current route used by new enemies. *)
let path game = game.path

(** [enemies game] is the list of living enemies. *)
let enemies game = game.enemies

(** [towers game] is the list of placed defenses. *)
let towers game = game.towers

(** [gold game] is the player's remaining currency. *)
let gold game = game.gold

(** [lives game] is the number of lives remaining. *)
let lives game = game.lives

(** [tick game] is the number of elapsed simulation steps. *)
let tick game = game.tick

(** [status game] is Running, Won, or Lost. *)
let status game = game.status

(** [shots game] is the visual event list from the latest tick. *)
let shots game = game.shots

(** [lost game] holds if the base has no lives remaining. *)
let lost game = game.status = Lost

(** [won game] holds after all scheduled enemies have been resolved. *)
let won game = game.status = Won

(** [defeated game] counts enemies defeated by towers. *)
let defeated game = game.defeated

(** [difficulty game] is the selected difficulty. *)
let difficulty game = game.difficulty

(** [difficulty_name difficulty] is its display name. *)
let difficulty_name = function Easy -> "Easy" | Medium -> "Medium" | Hard -> "Hard"

(** [starting_gold difficulty] is the initial budget. *)
let starting_gold = function Easy -> 100 | Medium -> 80 | Hard -> 65

(** [starting_lives difficulty] is the initial base health. *)
let starting_lives = function Easy -> 5 | Medium -> 4 | Hard -> 3

(** [health_percent difficulty] is the enemy health multiplier in percent. *)
let health_percent = function Easy -> 100 | Medium -> 150 | Hard -> 200

(** [reward_percent difficulty] is the reward multiplier in percent. *)
let reward_percent = function Easy -> 100 | Medium -> 85 | Hard -> 70

(** [tick_seconds difficulty] is the real-time duration of a simulation tick. *)
let tick_seconds = function Easy -> 0.32 | Medium -> 0.256 | Hard -> 0.32 /. 1.5

(** [endless game] holds in a post-campaign run. *)
let endless game = game.endless_start <> None

(** [wave game] is the current scheduled wave number. *)
let wave game = match game.endless_start with
  | None -> min 5 (1 + game.tick / 36)
  | Some start -> 6 + max 0 (game.tick - start - 1) / 36

(** [total_waves] is the number of campaign waves. *)
let total_waves = 5

(** [enemy_health game kind] is the health of a newly spawned enemy. *)
let enemy_health game kind =
  Enemy.max_health kind * health_percent game.difficulty / 100
  * (100 + 40 * max 0 (wave game - 5)) / 100

(** [enemy_reward game kind] is the reward for defeating that kind. *)
let enemy_reward game kind = max 1 (Enemy.bounty kind * reward_percent game.difficulty / 100)

(** [spawn_at game tick] describes the deterministic spawns at [tick]. *)
let spawn_at game tick = match game.endless_start with
  | None -> List.filter_map (fun (at, kind) -> if at = tick then Some kind else None) schedule
  | Some start ->
      let elapsed = tick - start - 1 in
      if elapsed < 0 then [] else
      let round = elapsed / 36 in
      let offset = elapsed mod 36 in
      let gap = max 1 (5 - round) in
      if offset mod gap <> 0 then []
      else [match (offset / gap) mod 5 with
        | 0 -> Enemy.Titan | 1 -> Enemy.Shield | 2 -> Enemy.Runner
        | 3 -> Enemy.Tank | _ -> Enemy.Grunt]

(** [next_spawn game] returns the next scheduled enemy arrival. *)
let next_spawn game = match game.endless_start with
  | None -> (match List.find_opt (fun (at, _) -> at > game.tick) schedule with
      | None -> None | Some (at, _) -> Some at)
  | Some _ ->
      let rec search tick = if spawn_at game tick <> [] then Some tick else search (tick + 1) in
      search (game.tick + 1)

(** [continue_endless game] resumes a victorious campaign without resetting resources. *)
let continue_endless game =
  if game.status <> Won then Error "Finish the campaign first"
  else Ok { game with status = Running; endless_start = Some game.tick; shots = [] }

(** [occupied game] returns tower coordinates. *)
let occupied game = List.map (fun tower -> tower.Tower.position) game.towers

(** [enemy_position game enemy] is the enemy's position on its own route.
    A legacy enemy without a route uses the game's current route. *)
let enemy_position game enemy =
  let route = if enemy.Enemy.route = [] then game.path else enemy.Enemy.route in
  List.nth route enemy.Enemy.path_index

(** [create_with_difficulty difficulty map] starts a campaign at that difficulty. *)
let create_with_difficulty difficulty map =
  match Pathfinding.find_path map with
  | None -> Error "Cannot create a game without a path to the base"
  | Some route ->
      Ok { map; path = route; enemies = [Enemy.spawn_with_health 0 Enemy.Grunt route (30 * health_percent difficulty / 100)];
           towers = []; gold = starting_gold difficulty; lives = starting_lives difficulty; tick = 0;
           next_enemy_id = 1; status = Running; shots = []; difficulty; endless_start = None; defeated = 0 }

(** [create map] starts an Easy campaign. *)
let create map = create_with_difficulty Easy map

(** [reroute_enemies game blocked] returns new valid routes for all enemies or
    None when a tower would strand an existing enemy. *)
let reroute_enemies game blocked =
  let rec loop acc = function
    | [] -> Some (List.rev acc)
    | enemy :: rest ->
        let start = enemy_position game enemy in
        match Pathfinding.find_route game.map ~start ~blocked with
        | None -> None
        | Some route -> loop (Enemy.reroute enemy route :: acc) rest
  in
  loop [] game.enemies

(** [place_tower_kind game kind p] builds on a free buildable tile if affordable
    and if the new obstruction preserves paths for every enemy and new spawns. *)
let place_tower_kind game kind p =
  if game.status <> Running then Error "The game is over"
  else if not (Map.can_place_tower game.map p) then
    Error "Towers must be placed on a T tile"
  else if List.exists (equal_position p) (occupied game) then
    Error "There is already a tower at that position"
  else if List.exists (fun enemy -> equal_position p (enemy_position game enemy)) game.enemies then
    Error "Cannot build on an enemy"
  else if game.gold < Tower.price kind then Error "Not enough gold"
  else
    let blocked = p :: occupied game in
    match Pathfinding.find_route game.map
            ~start:(Map.start_position game.map) ~blocked with
    | None -> Error "Tower would block every route to the base"
    | Some route ->
        match reroute_enemies game blocked with
        | None -> Error "Tower would trap an existing enemy"
        | Some enemies ->
            Ok { game with path = route; enemies;
              towers = game.towers @ [Tower.create_kind kind p];
              gold = game.gold - Tower.price kind }

(** [place_tower game p] constructs a default cannon (MS2 interface). *)
let place_tower game p = place_tower_kind game Tower.Cannon p

(** [update_tower game p f] applies [f] to the tower at [p], if any. *)
let update_tower game p f =
  let rec loop acc = function
    | [] -> Error "No tower at that position"
    | tower :: rest when equal_position tower.Tower.position p ->
        (match f tower with
         | Error _ as error -> error
         | Ok (new_tower, expense) ->
             if game.gold < expense then Error "Not enough gold"
             else Ok { game with towers = List.rev_append acc (new_tower :: rest);
                                 gold = game.gold - expense })
    | tower :: rest -> loop (tower :: acc) rest
  in
  if game.status <> Running then Error "The game is over"
  else loop [] game.towers

(** [upgrade_tower game p] purchases an upgrade, up to level three. *)
let upgrade_tower game p =
  update_tower game p (fun tower ->
    match Tower.upgrade tower with
    | Error _ as error -> error
    | Ok upgraded -> Ok (upgraded, Tower.upgrade_cost tower))

(** [set_targeting game p mode] selects First, Last, or Strongest priority. *)
let set_targeting game p mode =
  update_tower game p (fun tower -> Ok (Tower.set_targeting tower mode, 0))

(** [sell_tower game p] removes the tower at [p], refunds half of its total
    investment, and recomputes routes through the newly available tile. *)
let sell_tower game p =
  if game.status <> Running then Error "The game is over"
  else match List.find_opt (fun tower -> equal_position p tower.Tower.position) game.towers with
    | None -> Error "No tower at that position"
    | Some tower ->
        let towers = List.filter (fun other -> not (equal_position p other.Tower.position)) game.towers in
        let blocked = List.map (fun other -> other.Tower.position) towers in
        match Pathfinding.find_route game.map ~start:(Map.start_position game.map) ~blocked,
              reroute_enemies game blocked with
        | Some path, Some enemies ->
            Ok { game with towers; path; enemies; gold = game.gold + Tower.refund tower }
        | _ -> Error "Could not recompute paths"

(** [choose_target game tower enemies] selects one in-range enemy, if any. *)
let choose_target game tower enemies =
  let candidates = List.filter (fun enemy ->
    not (Enemy.is_dead enemy) && Tower.in_range tower (enemy_position game enemy)) enemies in
  let compare_enemy a b =
    let path_progress enemy = enemy.Enemy.path_index - List.length enemy.Enemy.route in
    let remaining_health enemy = enemy.Enemy.health in
    let first_compare = match tower.Tower.targeting with
      | Tower.First -> compare (path_progress b) (path_progress a)
      | Tower.Last -> compare (path_progress a) (path_progress b)
      | Tower.Strongest -> compare (remaining_health b) (remaining_health a)
    in
    if first_compare <> 0 then first_compare else compare a.Enemy.id b.Enemy.id
  in
  match List.sort compare_enemy candidates with
  | [] -> None | chosen :: _ -> Some chosen

(** [fire_towers game enemies] applies shots in placement order and updates
    each cooldown. Dead enemies are retained for rewards but excluded from targeting, so later towers never
    aim at an enemy that has already been destroyed earlier in the same tick. *)
let fire_towers game enemies =
  let rec loop living_enemies acc shots = function
    | [] -> List.rev acc, living_enemies, List.rev shots
    | tower :: rest ->
        if not (Tower.ready tower) then
          loop living_enemies (Tower.after_tick tower ~fired:false :: acc) shots rest
        else
          match choose_target game tower living_enemies with
          | None -> loop living_enemies (Tower.after_tick tower ~fired:false :: acc) shots rest
          | Some target ->
              let target_pos = enemy_position game target in
              let damaged = List.map (fun enemy ->
                let p = enemy_position game enemy in
                let dx = p.x - target_pos.x and dy = p.y - target_pos.y in
                if Enemy.is_dead enemy then enemy
                else if enemy.Enemy.id = target.Enemy.id then Tower.attack tower enemy
                else if tower.Tower.kind = Tower.Mortar && dx * dx + dy * dy <= 2 then
                  Enemy.take_damage enemy (tower.Tower.damage / 2)
                else if tower.Tower.kind = Tower.Tesla && Tower.in_range tower p then
                  Enemy.take_damage enemy (tower.Tower.damage / 2)
                else enemy) living_enemies in
              let shots = List.fold_left2 (fun acc old updated ->
                if old.Enemy.health > updated.Enemy.health then
                  { origin = tower.Tower.position; destination = enemy_position game old;
                    weapon = tower.Tower.kind } :: acc
                else acc) shots living_enemies damaged in
              loop damaged (Tower.after_tick tower ~fired:true :: acc) shots rest
  in
  loop enemies [] [] game.towers

(** [next_tick game] performs movement, arrivals, combat, rewards, spawns, and
    win/loss updates. Terminal states remain unchanged. *)
let next_tick game =
  if game.status <> Running then game
  else
    let new_tick = game.tick + 1 in
    let moved = List.map (fun enemy ->
      Enemy.move enemy ~path_length:(List.length enemy.Enemy.route)) game.enemies in
    let arrived, active = List.partition (fun enemy ->
      Enemy.reached_base enemy ~path_length:(List.length enemy.Enemy.route)) moved in
    let remaining_lives = max 0 (game.lives - List.length arrived) in
    if remaining_lives = 0 then
      { game with tick = new_tick; lives = 0; enemies = []; status = Lost; shots = [] }
    else
      let intermediate = { game with tick = new_tick; lives = remaining_lives } in
      let towers, damaged, shots = fire_towers intermediate active in
      let dead, survivors = List.partition Enemy.is_dead damaged in
      let earned = List.fold_left (fun amount enemy ->
        amount + enemy_reward game enemy.Enemy.kind) 0 dead in
      let scheduled = spawn_at intermediate new_tick in
      let spawned = List.mapi (fun offset kind ->
        Enemy.spawn_with_health (game.next_enemy_id + offset) kind game.path (enemy_health intermediate kind)) scheduled in
      let enemies = survivors @ spawned in
      let status =
        if not (endless game) && enemies = [] && not (List.exists (fun (at_tick, _) -> at_tick > new_tick) schedule)
        then Won else Running
      in
      { intermediate with towers; enemies; status; shots;
        gold = game.gold + earned; defeated = game.defeated + List.length dead;
        next_enemy_id = game.next_enemy_id + List.length spawned }

(* Save format is intentionally textual, versioned, and parsed without Marshal.
   All values are checked before a saved state is accepted. *)

(** [export game] encodes the full game state in a versioned plain-text format. *)
let export game =
  let tiles = String.split_on_char '\n' (Map.to_string game.map) in
  let tower_line tower =
    let kind = match tower.Tower.kind with Tower.Cannon -> 0 | Tower.Sniper -> 1 | Tower.Rapid -> 2 | Tower.Mortar -> 3 | Tower.Tesla -> 4 in
    let targeting = match tower.Tower.targeting with Tower.First -> 0 | Tower.Last -> 1 | Tower.Strongest -> 2 in
    Printf.sprintf "T %d %d %d %d %d %d" tower.Tower.position.x
      tower.Tower.position.y kind tower.Tower.level targeting tower.Tower.cooldown
  in
  let enemy_line enemy =
    let kind = match enemy.Enemy.kind with Enemy.Grunt -> 0 | Enemy.Runner -> 1 | Enemy.Tank -> 2 | Enemy.Shield -> 3 | Enemy.Titan -> 4 in
    let pos = enemy_position game enemy in
    Printf.sprintf "E %d %d %d %d %d %d %d" enemy.Enemy.id kind enemy.Enemy.health
      pos.x pos.y enemy.Enemy.move_clock enemy.Enemy.initial_health
  in
  let tiles = List.filter (fun line -> line <> "") tiles in
  String.concat "\n" (
    ["TD5"; Printf.sprintf "MODE %s %d" (difficulty_name game.difficulty) (Option.value ~default:(-1) game.endless_start); Printf.sprintf "MAP %d" (List.length tiles)] @ tiles @
    [Printf.sprintf "STATE %d %d %d %d %d" game.gold game.lives game.tick game.next_enemy_id game.defeated;
     Printf.sprintf "TOWERS %d" (List.length game.towers)] @
    List.map tower_line game.towers @
    [Printf.sprintf "ENEMIES %d" (List.length game.enemies)] @
    List.map enemy_line game.enemies @ ["END"; ""])

(** [import text] parses and validates a saved game, or returns an error. *)
let import text =
  let fail message = failwith ("Invalid save: " ^ message) in
  let lines = String.split_on_char '\n' text |> List.map String.trim in
  let lines = List.filter (fun line -> line <> "") lines in
  let pop lines = match lines with [] -> fail "unexpected end" | head :: tail -> head, tail in
  let fields line = String.split_on_char ' ' line |> List.filter ((<>) "") in
  let number str = match int_of_string_opt str with
    | Some value -> value | None -> fail "expected integer" in
  let positive_count value = if value < 0 || value > 10000 then fail "invalid count" else value in
  let read_count tag lines =
    let header, rest = pop lines in
    match fields header with
    | [name; count] when name = tag -> positive_count (number count), rest
    | _ -> fail ("expected " ^ tag)
  in
  let rec take count acc lines =
    if count = 0 then List.rev acc, lines
    else let line, rest = pop lines in take (count - 1) (line :: acc) rest
  in
  try
    let header, lines = pop lines in
    let difficulty, endless_start, lines =
      if header = "TD4" then Easy, None, lines
      else if header = "TD5" then
        let mode, rest = pop lines in
        (match fields mode with
         | ["MODE"; name; start] ->
             let difficulty = match name with "Easy" -> Easy | "Medium" -> Medium | "Hard" -> Hard | _ -> fail "unknown difficulty" in
             let start = number start in
             if start < -1 then fail "invalid endless start";
             difficulty, (if start = -1 then None else Some start), rest
         | _ -> fail "missing MODE")
      else fail "wrong save version" in
    let row_count, lines = read_count "MAP" lines in
    let tile_rows, lines = take row_count [] lines in
    let map = match Parser.parse_string (String.concat "\n" tile_rows) with
      | Ok map -> map | Error message -> fail message in
    let state_line, lines = pop lines in
    let gold, lives, tick, next_enemy_id, defeated = match fields state_line with
      | ["STATE"; a; b; c; d] when header = "TD4" -> number a, number b, number c, number d, -1
      | ["STATE"; a; b; c; d; e] when header = "TD5" -> number a, number b, number c, number d, number e
      | _ -> fail "expected STATE" in
    if (header = "TD5" && (defeated < 0 || defeated > next_enemy_id)) || gold < 0 || lives < 0 || lives > starting_lives difficulty || tick < 0 || next_enemy_id < 1 then
      fail "invalid state values";
    (match endless_start with Some start when start < 160 || start > tick -> fail "invalid endless start" | _ -> ());
    let tower_count, lines = read_count "TOWERS" lines in
    let tower_lines, lines = take tower_count [] lines in
    let towers = List.map (fun line -> match fields line with
      | ["T"; x; y; kind; level; target; cooldown] ->
          let p = { x = number x; y = number y } in
          let kind = match number kind with 0 -> Tower.Cannon | 1 -> Tower.Sniper
            | 2 -> Tower.Rapid | 3 -> Tower.Mortar | 4 -> Tower.Tesla | _ -> fail "unknown tower kind" in
          let level = number level in
          let mode = match number target with 0 -> Tower.First | 1 -> Tower.Last
            | 2 -> Tower.Strongest | _ -> fail "invalid targeting" in
          let cooldown = number cooldown in
          if not (Map.can_place_tower map p) || level < 1 || level > 3
             || cooldown < 0 || cooldown >= Tower.attack_interval kind then
            fail "invalid tower";
          let rec raise_level tower remaining =
            if remaining = 0 then tower
            else match Tower.upgrade tower with
              | Ok upgraded -> raise_level upgraded (remaining - 1)
              | Error message -> fail message in
          let tower = raise_level (Tower.create_kind kind p) (level - 1) in
          { (Tower.set_targeting tower mode) with cooldown }
      | _ -> fail "malformed tower") tower_lines in
    let blocked = List.map (fun tower -> tower.Tower.position) towers in
    if List.length (List.sort_uniq compare blocked) <> List.length blocked then
      fail "duplicate towers";
    let route = match Pathfinding.find_route map ~start:(Map.start_position map) ~blocked with
      | Some route -> route | None -> fail "blocked spawn-to-base route" in
    let enemy_count, lines = read_count "ENEMIES" lines in
    let enemy_lines, lines = take enemy_count [] lines in
    let enemies = List.map (fun line -> match fields line with
      | ["E"; id; kind; health; x; y; move_clock; saved_health] ->
          let id = number id and health = number health in
          let kind = match number kind with 0 -> Enemy.Grunt | 1 -> Enemy.Runner
            | 2 -> Enemy.Tank | 3 -> Enemy.Shield | 4 -> Enemy.Titan | _ -> fail "unknown enemy kind" in
          let start = { x = number x; y = number y } in
          let move_clock = number move_clock in
          let initial_health = if header = "TD4" then Enemy.max_health kind else number saved_health in
          if initial_health <= 0 || initial_health > 100000000 || id < 0 || id >= next_enemy_id || health <= 0
             || health > initial_health
             || move_clock < 0 || move_clock >= Enemy.interval kind then
            fail "invalid enemy";
          let enemy_route = match Pathfinding.find_route map ~start ~blocked with
            | Some (_ :: _ :: _ as route) -> route
            | _ -> fail "stranded enemy or enemy already at base" in
          { (Enemy.spawn_with_health id kind enemy_route initial_health) with health; move_clock }
      | _ -> fail "malformed enemy") enemy_lines in
    let ids = List.map (fun enemy -> enemy.Enemy.id) enemies in
    if List.length (List.sort_uniq compare ids) <> List.length ids then
      fail "duplicate enemy IDs";
    let end_line, remaining = pop lines in
    if end_line <> "END" || remaining <> [] then fail "trailing data";
    (* Status is reconstructed rather than trusted from an unvalidated file. *)
    let status =
      if lives = 0 then Lost
      else if endless_start = None && enemies = [] && not (List.exists (fun (when_tick, _) -> when_tick > tick) schedule)
      then Won else Running in
    let expected_count = List.length (List.filter (fun (at_tick, _) ->
      if lives = 0 then at_tick < tick else at_tick <= tick) schedule) in
    if (endless_start = None && next_enemy_id <> expected_count) ||
       (endless_start <> None && next_enemy_id < List.length schedule) ||
       (lives = 0 && enemies <> []) ||
       List.exists (fun enemy -> enemy.Enemy.id >= next_enemy_id) enemies then
      fail "inconsistent enemy identifiers";
    let defeated = if defeated < 0 then max 0 (next_enemy_id - List.length enemies - (starting_lives difficulty - lives)) else defeated in
    Ok { map; path = route; enemies; towers; gold; lives; tick;
         next_enemy_id; status; shots = []; difficulty; endless_start; defeated }
  with Failure message -> Error message
