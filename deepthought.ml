let render_deepthought ?(head = 0) ?(state = "-") ?(next_state = "-")
    ?(left_width = 6) ?(right_width = 7) ?(blank = ' ') tape =
  let length = String.length tape in
  if head < 0 || head > length then
    invalid_arg "Deep Thought: head must be between 0 and the tape length";
  if left_width < 0 || right_width < 0 then
    invalid_arg "Deep Thought: tape widths must be nonnegative";

  let printable symbol =
    if symbol >= ' ' && symbol <= '~' then symbol else '?'
  in
  let state_field width value =
    let value =
      if String.length value <= width then value
      else String.sub value 0 (width - 3) ^ "..."
    in
    String.map printable value
  in
  let next_lines =
    let length = String.length next_state in
    let normalized = Buffer.create length in
    let is_char index c = index < length && next_state.[index] = c in
    let rec copy index =
      if index < length then
        match next_state.[index] with
        | '\r' ->
            Buffer.add_char normalized '\n';
            copy (index + if is_char (index + 1) '\n' then 2 else 1)
        | '\\' when is_char (index + 1) 'r'
                    && is_char (index + 2) '\\' && is_char (index + 3) 'n' ->
            Buffer.add_char normalized '\n';
            copy (index + 4)
        | '\\' when is_char (index + 1) 'n' ->
            Buffer.add_char normalized '\n';
            copy (index + 2)
        | c ->
            Buffer.add_char normalized c;
            copy (index + 1)
    in
    copy 0;
    String.split_on_char '\n' (Buffer.contents normalized)
  in
  let next_line index =
    match List.nth_opt next_lines index with
    | Some line -> state_field 20 line
    | None -> ""
  in
  let cabinet_top = Printf.sprintf {|                                .----------------------.
                               /________________________\
                      .-------|      D E E P             |-------.
.------------------.  |       |        T H O U G H T     |       |    .----------------------.
| STATE            |  | .---. | .----------------------. | .---. | -- | NEXT STATE           |
| %-16s |--| |:::| | |    |  |     +---+    | | |:::| |    | %-20s |
'------------------'  | |:::| | |    +--+     .---+    | | |:::| |    | %-20s |
                      | |:::| | |       |     +---.    | | |:::| |    | %-20s |
                      | '---' | '----------------------' | '---' |    '----------------------'|}
    (state_field 16 state) (next_line 0) (next_line 1) (next_line 2)
  in
  let cabinet_bottom = {|                      |  o o  |   LIFE, THE UNIVERSE,    |  o o  |
                      |       |      AND EVERYTHING      |       |
                      '-------+--------------------------+-------'
                             /  [] [] [] [] [] [] [] []   \
                            /______________________________\
                                | |                  | |
                             ___|_|__________________|_|___
                            /______________________________\|} in

  let blank = printable blank in
  let symbol_at index =
    if index < 0 || index >= length || tape.[index] = ' ' then blank
    else printable tape.[index]
  in
  let cells count cell = String.concat "" (List.init count cell) in
  let tape_indent = String.make (8 * max 0 (4 - left_width)) ' ' in
  let border =
    tape_indent ^ "...+" ^ cells left_width (fun _ -> "-------+") ^ "===============+"
    ^ cells right_width (fun _ -> "-------+") ^ "..."
  in
  let spacer =
    tape_indent ^ "   |" ^ cells left_width (fun _ -> "       |") ^ "               |"
    ^ cells right_width (fun _ -> "       |")
  in
  let draw_cell index = Printf.sprintf "   %c   |" (symbol_at index) in
  let display =
    tape_indent ^ "   |" ^ cells left_width (fun i -> draw_cell (head - left_width + i))
    ^ Printf.sprintf "     [ %c ]     |" (symbol_at head)
    ^ cells right_width (fun i -> draw_cell (head + 1 + i))
  in
  let cabinet_shift = String.make (8 * max 0 (left_width - 4)) ' ' in
  let align_cabinet cabinet =
    String.split_on_char '\n' cabinet
    |> List.map (fun line -> cabinet_shift ^ line)
    |> String.concat "\n"
  in
  String.concat "\n"
    [
      align_cabinet cabinet_top;
      border;
      spacer;
      display;
      spacer;
      border;
      align_cabinet cabinet_bottom;
    ]

let deepthought =
  let previous_height = ref 0 in
  fun ?(head = 0) ?state ?next_state ?left_width ?right_width ?blank ?log
      ?(move_up = 0) tape ->
    if move_up < 0 then invalid_arg "Deep Thought: move_up must be nonnegative";
    let drawing =
      render_deepthought ~head ?state ?next_state ?left_width ?right_width ?blank tape
    in
    let rows = String.split_on_char '\n' drawing in
    let frame = Buffer.create 2048 in
    (* An echoed Enter moves the cursor down one row after the previous frame. *)
    if move_up > 0 then Printf.bprintf frame "\027[%dF" move_up;
    if !previous_height > 0 then
      Printf.bprintf frame "\027[%dF" !previous_height;
    (match log with
     | None -> ()
     | Some message ->
         (* Replace the old frame with the log, then draw below it. *)
         for _ = 1 to !previous_height do
           Buffer.add_string frame "\027[2K\027[E"
         done;
         if !previous_height > 0 then
           Printf.bprintf frame "\027[%dF" !previous_height;
         Buffer.add_string frame "\r\027[2K";
         Buffer.add_string frame
           (String.map (fun c -> if c < ' ' || c = '\127' then ' ' else c) message);
         Buffer.add_string frame "\r\n");
    (* Keep each drawing row on one terminal line, even for long tapes. *)
    Buffer.add_string frame "\027[?7l";
    List.iter
      (fun row ->
        Buffer.add_string frame "\r\027[2K";
        Buffer.add_string frame row;
        Buffer.add_char frame '\n')
      rows;
    Buffer.add_string frame "\r\027[?7h";
    output_string stdout (Buffer.contents frame);
    flush stdout;
    previous_height := List.length rows