(* Loads a level and launches the graphical or terminal frontend. *)
let () =
  let terminal, filename =
    match Array.to_list Sys.argv with
    | [ _ ] -> (false, "maps/campaign.map")
    | [ _; "--terminal" ] -> (true, "maps/campaign.map")
    | [ _; "--terminal"; file ] -> (true, file)
    | [ _; file ] -> (false, file)
    | _ ->
        prerr_endline "Usage: dune exec ./bin/main.exe -- [--terminal] [map]";
        exit 1
  in
  match Parser.load filename with
  | Error message ->
      prerr_endline ("Map error: " ^ message);
      exit 1
  | Ok map -> (
      match Game.create map with
      | Error message ->
          prerr_endline ("Game error: " ^ message);
          exit 1
      | Ok game -> (
          if terminal then Terminal_ui.run game
          else
            try Gui.run game
            with Graphics.Graphic_failure message ->
              prerr_endline ("Graphics error: " ^ message);
              prerr_endline "Try --terminal if your display is unavailable.";
              exit 1))
