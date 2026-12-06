open Game_types

(** [tile_of_char c] translates a map character, if recognized. *)
let tile_of_char = function
  | '.' -> Some Empty | '#' -> Some Path | 'S' -> Some Start
  | 'B' -> Some Base | 'T' -> Some Buildable | _ -> None

(** [parse_string input] loads a validated rectangular, connected map. *)
let parse_string input =
  let strip_cr line =
    let length = String.length line in
    if length > 0 && line.[length - 1] = '\r' then String.sub line 0 (length - 1)
    else line in
  let lines = String.split_on_char '\n' input |> List.map strip_cr in
  let lines = match List.rev lines with "" :: rest -> List.rev rest | _ -> lines in
  let rec parse_rows y acc = function
    | [] -> Map.of_rows (List.rev acc)
    | line :: rest ->
        let rec parse_chars x acc =
          if x = String.length line then Ok (List.rev acc)
          else match tile_of_char line.[x] with
            | Some tile -> parse_chars (x + 1) (tile :: acc)
            | None -> Error (Printf.sprintf "Invalid tile '%c' at line %d, column %d"
                                line.[x] (y + 1) (x + 1))
        in
        match parse_chars 0 [] with
        | Error _ as error -> error
        | Ok row -> parse_rows (y + 1) (row :: acc) rest
  in
  match parse_rows 0 [] lines with
  | Error _ as error -> error
  | Ok map ->
      match Pathfinding.find_path map with
      | None -> Error "No path from spawn (S) to base (B)"
      | Some _ -> Ok map

(** [load filename] reads a map file or reports an error. *)
let load filename =
  try
    let channel = open_in filename in
    let data =
      try let size = in_channel_length channel in
          let contents = really_input_string channel size in
          close_in channel; contents
      with error -> close_in_noerr channel; raise error
    in
    parse_string data
  with Sys_error message -> Error ("Cannot read map: " ^ message)
