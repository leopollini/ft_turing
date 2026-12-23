type action =
	| Right
	| Left


type tape = {
	left : char list;
	current : char;
	right : char list;
}

type transition_t = {
	to_state : state;
	print : char;
	move : action;
}

and transition = {
	debug : transition_t;
	operate : machine -> machine;
}

and state = {
	name : string;
	transitions : (char, transition) Hashtbl.t;
}


and machine = {
	name : string;
	tape : tape;
	dict : char list;
	halt : string list;
	states_names : string list;
	states : (string, state) Hashtbl.t;
	state : state;
	stopped : bool;
	blank : char;
	steps : int;
}
