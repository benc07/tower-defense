open Game_types

type command =
  | Show
  | Place of position
  | Build of Tower.kind * position
  | Upgrade of position
  | Sell of position
  | Target of position * Tower.targeting
  | Next
  | Steps of int
  | Save of string
  | Load of string
  | Endless
  | Help
  | Quit

(** [words input] splits whitespace-delimited command tokens. *)
let words input =
  String.split_on_char ' ' (String.trim input)
  |> List.filter (fun part -> part <> "")

(** [parse_kind name] recognizes a tower kind name. *)
let parse_kind = function
  | "cannon" -> Some Tower.Cannon
  | "sniper" -> Some Tower.Sniper
  | "rapid" -> Some Tower.Rapid
  | "mortar" -> Some Tower.Mortar
  | "tesla" -> Some Tower.Tesla
  | _ -> None

(** [parse_target name] recognizes a targeting priority. *)
let parse_target = function
  | "first" -> Some Tower.First
  | "last" -> Some Tower.Last
  | "strongest" -> Some Tower.Strongest
  | _ -> None

(** [parse_command input] recognizes the terminal game commands. *)
let parse_command input =
  let pos x y =
    match (int_of_string_opt x, int_of_string_opt y) with
    | Some x, Some y -> Some { x; y }
    | _ -> None
  in
  match words input with
  | [ "show" ] -> Ok Show
  | [ "next" ] -> Ok Next
  | [ "help" ] -> Ok Help
  | [ "quit" ] -> Ok Quit
  | [ "endless" ] -> Ok Endless
  | [ "place"; x; y ] -> (
      match pos x y with
      | Some p -> Ok (Place p)
      | None -> Error "Usage: place <integer-x> <integer-y>")
  | [ "build"; kind; x; y ] -> (
      match (parse_kind kind, pos x y) with
      | Some kind, Some p -> Ok (Build (kind, p))
      | _ -> Error "Usage: build <cannon|sniper|rapid|mortar|tesla> <x> <y>")
  | [ "upgrade"; x; y ] -> (
      match pos x y with
      | Some p -> Ok (Upgrade p)
      | None -> Error "Usage: upgrade <x> <y>")
  | [ "sell"; x; y ] -> (
      match pos x y with
      | Some p -> Ok (Sell p)
      | None -> Error "Usage: sell <x> <y>")
  | [ "target"; x; y; mode ] -> (
      match (pos x y, parse_target mode) with
      | Some p, Some mode -> Ok (Target (p, mode))
      | _ -> Error "Usage: target <x> <y> <first|last|strongest>")
  | [ "steps"; n ] -> (
      match int_of_string_opt n with
      | Some n when n > 0 && n <= 1000 -> Ok (Steps n)
      | _ -> Error "Usage: steps <1..1000>")
  | [ "save"; filename ] -> Ok (Save filename)
  | [ "load"; filename ] -> Ok (Load filename)
  | _ -> Error "Unknown command. Type help for available commands."

(** [render game] produces an ASCII board and status without modifying state. *)
let render game =
  let map = Game.map game in
  let rows =
    Array.init (Map.height map) (fun y ->
        Array.init (Map.width map) (fun x ->
            match Map.get_tile map { x; y } with
            | Some Empty -> '.'
            | Some Path -> '#'
            | Some Start -> 'S'
            | Some Base -> 'B'
            | Some Buildable -> 'T'
            | None -> '?'))
  in
  List.iter
    (fun tower ->
      let p = tower.Tower.position in
      rows.(p.y).(p.x) <-
        (match tower.Tower.kind with
        | Tower.Cannon -> 'C'
        | Tower.Sniper -> 'N'
        | Tower.Rapid -> 'R'
        | Tower.Mortar -> 'M'
        | Tower.Tesla -> 'Z'))
    (Game.towers game);
  List.iter
    (fun enemy ->
      let p = Game.enemy_position game enemy in
      rows.(p.y).(p.x) <-
        (match enemy.Enemy.kind with
        | Enemy.Grunt -> 'E'
        | Enemy.Runner -> 'F'
        | Enemy.Tank -> 'K'
        | Enemy.Shield -> 'H'
        | Enemy.Titan -> 'X'))
    (Game.enemies game);
  let board =
    Array.to_list rows
    |> List.map (fun row -> String.init (Array.length row) (Array.get row))
    |> String.concat "\n"
  in
  let outcome =
    match Game.status game with
    | Game.Running -> "RUNNING"
    | Game.Won -> "WON"
    | Game.Lost -> "LOST"
  in
  Printf.sprintf
    "Gold: %d | Lives: %d | Tick: %d | Wave: %s | Enemies: %d | %s\n%s"
    (Game.gold game) (Game.lives game) (Game.tick game)
    (if Game.endless game then Printf.sprintf "%d (endless)" (Game.wave game)
     else Printf.sprintf "%d/%d" (Game.wave game) Game.total_waves)
    (List.length (Game.enemies game))
    outcome board

(** [help] describes the terminal commands. *)
let help =
  "Commands: show | place x y | build cannon|sniper|rapid|mortar|tesla x y | \
   upgrade x y | sell x y | target x y first|last|strongest | next | steps n | \
   save file | load file | endless | help | quit"

(** [advance n game] advances the game up to [n] ticks. *)
let rec advance n game =
  if n <= 0 then game else advance (n - 1) (Game.next_tick game)

(** [run game] starts an interactive terminal session; EOF exits cleanly. *)
let run initial =
  let rec loop game =
    print_endline (render game);
    print_string "> ";
    flush stdout;
    match read_line () with
    | exception End_of_file -> print_endline "Goodbye."
    | input -> (
        match parse_command input with
        | Error message ->
            print_endline message;
            loop game
        | Ok Quit -> print_endline "Goodbye."
        | Ok Help ->
            print_endline help;
            loop game
        | Ok Show -> loop game
        | Ok Next -> loop (Game.next_tick game)
        | Ok (Steps n) -> loop (advance n game)
        | Ok (Save filename) ->
            (match Save.save filename game with
            | Ok () -> print_endline "Game saved."
            | Error message -> print_endline message);
            loop game
        | Ok (Load filename) -> (
            match Save.load filename with
            | Ok loaded ->
                print_endline "Game loaded.";
                loop loaded
            | Error message ->
                print_endline message;
                loop game)
        | Ok command -> (
            let outcome =
              match command with
              | Place p -> Game.place_tower game p
              | Build (kind, p) -> Game.place_tower_kind game kind p
              | Upgrade p -> Game.upgrade_tower game p
              | Sell p -> Game.sell_tower game p
              | Endless -> Game.continue_endless game
              | Target (p, mode) -> Game.set_targeting game p mode
              | _ -> Ok game
            in
            match outcome with
            | Ok updated ->
                print_endline "Action completed.";
                loop updated
            | Error message ->
                print_endline message;
                loop game))
  in
  print_endline help;
  loop initial
