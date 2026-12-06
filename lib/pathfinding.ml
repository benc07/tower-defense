open Game_types

(** [traversable map blocked p] checks terrain and tower occupancy. *)
let traversable map blocked p =
  not (List.exists (equal_position p) blocked)
  && match Map.get_tile map p with
     | Some (Start | Path | Base | Buildable) -> true
     | _ -> false

(** [terrain_cost map p] prefers existing road tiles while still allowing
    dynamic rerouting through buildable terrain when necessary. *)
let terrain_cost map p =
  match Map.get_tile map p with
  | Some (Start | Base | Path) -> 1
  | Some Buildable -> 4
  | _ -> max_int / 4

(** [neighbors p] lists orthogonally adjacent positions. *)
let neighbors p = [ { x = p.x + 1; y = p.y }; { x = p.x - 1; y = p.y };
                    { x = p.x; y = p.y + 1 }; { x = p.x; y = p.y - 1 } ]

(** [extract_min frontier] removes the frontier position with least cost. *)
let extract_min frontier =
  let compare_cost (cost1, p1) (cost2, p2) =
    let by_cost = compare cost1 cost2 in
    if by_cost <> 0 then by_cost
    else compare (p1.y, p1.x) (p2.y, p2.x)
  in
  match List.sort compare_cost frontier with
  | [] -> None
  | best :: rest -> Some (best, rest)

(** [find_route map ~start ~blocked] finds a lowest-cost walk from [start] to
    the base avoiding occupied tiles. Existing road tiles are preferred, but
    enemies may reroute across buildable terrain if towers block the road. *)
let find_route map ~start ~blocked =
  let goal = Map.base_position map in
  if not (traversable map blocked start) then None
  else
    let height = Map.height map and width = Map.width map in
    let inf = max_int / 4 in
    let dist = Array.make_matrix height width inf in
    let visited = Array.make_matrix height width false in
    let parent = Array.make_matrix height width None in
    let rec loop frontier =
      match extract_min frontier with
      | None -> ()
      | Some ((cost, p), frontier) ->
          if visited.(p.y).(p.x) then loop frontier
          else (
            visited.(p.y).(p.x) <- true;
            if not (equal_position p goal) then (
              let frontier =
                List.fold_left (fun frontier next ->
                  if not (traversable map blocked next) || visited.(next.y).(next.x) then frontier
                  else
                    let new_cost = cost + terrain_cost map next in
                    if new_cost < dist.(next.y).(next.x) then (
                      dist.(next.y).(next.x) <- new_cost;
                      parent.(next.y).(next.x) <- Some p;
                      (new_cost, next) :: frontier)
                    else frontier)
                  frontier (neighbors p)
              in
              loop frontier))
    in
    dist.(start.y).(start.x) <- 0;
    loop [0, start];
    if dist.(goal.y).(goal.x) = inf then None
    else
      let rec backtrack p acc =
        match parent.(p.y).(p.x) with
        | None -> p :: acc
        | Some previous -> backtrack previous (p :: acc)
      in
      Some (backtrack goal [])

(** [find_path map] is a preferred spawn-to-base route on unoccupied terrain. *)
let find_path map =
  find_route map ~start:(Map.start_position map) ~blocked:[]
