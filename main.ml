open Stats
open Types

(* Tape operations *)
let move_left new_current new_state machine =
	let tape = machine.tape in
	match tape.left with
	| [] -> {machine with state = new_state; steps = machine.steps+1; tape = {left = []; current = machine.blank; right = new_current :: tape.right}}
	| next :: rest -> {machine with state = new_state; steps = machine.steps+1; tape = {left = rest; current = next; right = new_current :: tape.right}}



let move_right new_current new_state machine =
	let tape = machine.tape in
	match tape.right with
	| [] -> {machine with state = new_state; steps = machine.steps+1; tape = {left = new_current :: tape.left; current = machine.blank; right = []}}
	| next :: rest -> {machine with state = new_state; steps = machine.steps+1; tape = {left = new_current :: tape.left; current = next; right = rest}}


(* Setup definition *)
let jget key jobj =
	let open Yojson.Basic.Util in
	jobj |> member key 


let create_transition t_t halts =
	let operation = (match t_t.move with
		| Right -> move_right t_t.print t_t.to_state
		| Left -> move_left t_t.print t_t.to_state
	) in
	match List.mem t_t.to_state.name halts with
	| false -> {
			debug = t_t;
			operate = operation
		}
	| true ->
		{
			debug = t_t;
			operate = (fun m -> {(operation m) with stopped = true});
		}

let check_char_exists ch dict =
	if not (List.mem ch dict) then
		raise (Failure ((String.make 1 ch) ^ ": not in dictionary"))
	else
		ch

let init_states transitions states_names dict halts =
	let open Yojson.Basic.Util in
	let res = Hashtbl.create 10 in
	List.iter
		(fun n ->
			Hashtbl.add res n {name = n; transitions = Hashtbl.create (List.length states_names)}
		)
		states_names
		; (* Create list without references *)
	List.iter
		(fun t ->
			let n = fst t in
			let s = Hashtbl.find res n in
			List.iter
				(fun case ->
					let acase = to_assoc case in
					Hashtbl.add s.transitions
						(acase |> List.assoc "read" |> to_string |> fun s -> check_char_exists s.[0] dict)
						(create_transition {
							to_state = Hashtbl.find res (acase |> List.assoc "to_state" |> to_string);
							print = (acase |> List.assoc "write" |> to_string |> fun s -> check_char_exists s.[0] dict);
							move = match (acase |> List.assoc "action" |> to_string) with
								| "LEFT" -> Left
								| "RIGHT" -> Right
								| _ -> raise (Failure "Bad json config")
							}
							halts
						)
				)
				(snd t |> to_list)
				;
		)
		transitions
		; (* Populate transitions *)
	
	(* Hashtbl.add res "hehe" {name = "lel"; transitions = (Hashtbl.create 1)}; *)
	res


let init_tape dict input_string blank =
	let right = match input_string with
	| "" -> []
	| s -> String.to_seq s |> List.of_seq in
	let (first, rest) = (match right with | [] -> (blank, []) | c :: rest -> ((check_char_exists c dict), rest)) in
	{
		left = [];
		right = rest;
		current = first;
	}


let setup_machine input_file input_string =
	let json = Yojson.Basic.from_file input_file in
	let open Yojson.Basic.Util in
	let dict = jget "alphabet" json |> to_list |> List.map (fun s -> (to_string s).[0]) in
	let states_names = jget "states" json |> to_list |> List.map to_string in
	let halt = jget "finals" json |> to_list |> List.map to_string in
	let states = init_states (json |> member "transitions" |> to_assoc) states_names dict halt in
	let blank = check_char_exists (jget "blank" json |> to_string |> fun s -> s.[0]) dict in
	{
		name = jget "name" json |> to_string;
		tape = init_tape dict input_string blank;
		dict = dict;
		states_names = states_names;
		state = (match Hashtbl.find_opt states (jget "initial" json |> to_string) with | Some s -> s | None -> raise (Failure ("Initial state does not exist")));
		states = states;
		halt = halt;
		stopped = false;
		blank = blank;
		steps = 0
	}

(* Step *)
let step machine =
	match Hashtbl.find_opt machine.state.transitions machine.tape.current with
	| Some t -> t.operate machine
	| None -> raise (Failure ("Cannot find a transition from state "^machine.state.name^" with symbol "^(String.make 1 machine.tape.current)))


let get_next_transition machine =
	match Hashtbl.find_opt machine.state.transitions machine.tape.current with 
	| Some t -> t.debug
	| None -> {to_state = machine.state; print = machine.blank; move = Right}

(* Better debug *)
let tape_to_string ?(state = "") tape =
	let s = match state with
	| "" -> ""
	| _ -> (state^" - ") in
	let left = List.rev tape.left |> List.to_seq |> String.of_seq in
	let right = List.to_seq tape.right |> String.of_seq in
	s ^ left ^ "[" ^ String.make 1 tape.current ^ "]" ^ right

let tape_to_string_clean tape =
	let left = List.rev tape.left |> List.to_seq |> String.of_seq in
	let right = List.to_seq tape.right |> String.of_seq in
	left ^ String.make 1 tape.current ^ right


let print_tape tape =
	print_endline (tape_to_string tape)

(* let print_transition transition = *)


let print_table table =
	Hashtbl.iter (fun key value ->
    	Printf.printf "%c -> (%s, %c, %s)\n" key value.debug.to_state.name value.debug.print (match value.debug.move with | Left -> "L" | Right -> "R")
	) table


let display machine =
	let next_tr = get_next_transition machine in
	Deepthought.deepthought
		~head:(List.length machine.tape.left)
		~move_up:1 ~state:machine.state.name
		~next_state:(next_tr.to_state.name ^ "\nPrinting: " ^ (String.make 1 next_tr.print) ^ "\nAction: " ^ (match next_tr.move with | Left -> "LEFT" | Right -> "RIGHT"))
		~log: (tape_to_string machine.tape ~state:machine.state.name)
		~blank: machine.blank
		(tape_to_string_clean machine.tape)

let rec run machine =
	display machine;
	ignore (read_line ());
	match machine.stopped with
	| true -> print_endline ("STOPPED after "^(machine.steps |> string_of_int)^" steps;\nResult: "^(tape_to_string_clean machine.tape))
	| false -> run (step machine)

	
let () =
	let input_tape = match Array.length Sys.argv with
	| 1 -> raise (Failure "Usage: ./ft_turing <machine_config.json> \"<input tape>\".")
	| 2 -> ""
	| _ -> Sys.argv.(2) in

	let machine = setup_machine Sys.argv.(1) input_tape in
	
	Stats.print_machine machine;

	run machine
	(* Deepthought.deepthought ~head:3 ~move_up:1 "asd";
	ignore (read_line ()); *)
