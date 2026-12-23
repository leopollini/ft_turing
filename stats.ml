open Types

(* [transitions state] returns rows as (read, (next_state, write, move)).
   Use 'L' and 'R' for left and right moves. *)
let print ~name ~states ~halt ~dict ~transitions =
  let groups = List.map (fun state -> (state, transitions state)) states in
  let state_width =
    List.fold_left (fun width state -> max width (String.length state)) 10 states
  in
  let next_width =
    List.fold_left
      (fun width (_, rows) ->
        List.fold_left
          (fun width (_, (next, _, _)) -> max width (String.length next))
          width rows)
      (String.length "Next state") groups
  in
  let columns state read write move next =
    Printf.printf "%-*s  %-7s %-7s %-7s %s\n" state_width state read write move next
  in
  let rule = String.make (max 52 (state_width + 26 + next_width)) '-' in
  let setting label value = Printf.printf "%-13s %s\n" label value in
  let symbol char = Printf.sprintf "%C" char in
  setting "Machine" name;
  setting "States" (String.concat ", " states);
  setting "Halt states" (String.concat ", " halt);
  setting "Dictionary" (String.concat "  " (List.map symbol dict));
  print_endline "\nTRANSITIONS";
  print_endline rule;
  columns "State" "Read" "Write" "Move" "Next state";
  List.iter
    (fun (state, rows) ->
      print_endline rule;
      match rows with
      | [] ->
          let description =
            if List.mem state halt then "(halting state)" else "(no transitions)"
          in
          Printf.printf "%-*s  %s\n" state_width state description
      | _ ->
          List.iteri
            (fun index (read, (next, write, move)) ->
              let label = if index = 0 then state else "" in
              columns label (" " ^ symbol read) (" " ^ symbol write)
                (Printf.sprintf "  %c" move) next)
            rows)
    groups

(* Load this after the machine type declarations. *)
let print_machine (machine) =
  let transitions state_name =
    match Hashtbl.find_opt machine.states state_name with
    | None -> []
    | Some state ->
        Hashtbl.to_seq state.transitions
        |> Seq.map (fun (read, transition) ->
               let debug = transition.debug in
               let move = match debug.move with Left -> 'L' | Right -> 'R' in
               (read, (debug.to_state.name, debug.print, move)))
        |> List.of_seq
  in
  print ~name:machine.name ~states:machine.states_names ~halt:machine.halt
    ~dict:machine.dict ~transitions
