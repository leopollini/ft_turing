let sos = "hehe"

let id s = s

let () =
	print_char (sos |> id |> fun s -> s.[0])