(** [save filename game] writes a complete game to [filename] and returns
    an error rather than raising for ordinary filesystem failures. *)
let save filename game =
  try
    let channel = open_out filename in
    (try output_string channel (Game.export game); close_out channel; Ok ()
     with error -> close_out_noerr channel; raise error)
  with Sys_error message -> Error ("Cannot save game: " ^ message)

(** [load filename] restores a validated game from disk or reports an error. *)
let load filename =
  try
    let channel = open_in filename in
    let contents =
      try let size = in_channel_length channel in
          if size > 1_000_000 then failwith "Save exceeds 1 MB";
          let data = really_input_string channel size in
          close_in channel; data
      with error -> close_in_noerr channel; raise error
    in
    Game.import contents
  with Sys_error message | Failure message -> Error ("Cannot load game: " ^ message)
     | End_of_file -> Error "Cannot load game: unexpected end of file"
