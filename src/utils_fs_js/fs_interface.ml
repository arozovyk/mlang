(* JavaScript filesystem implementation without file I/O *)

module Pos = struct
  type ofst = { sofst : int; eofst : int }

  type t = {
    pos_filename : string;
    pos_loc : Lexing.position * Lexing.position;
    pos_ofst : ofst;
  }

  type 'a marked = Mark of 'a * t

  let make filename loc ofst = { pos_filename = filename; pos_loc = loc; pos_ofst = ofst }

  let make_between p1 p2 =
    let b1, e1 = p1.pos_loc in
    let b2, e2 = p2.pos_loc in
    let b = if b1.Lexing.pos_cnum < b2.Lexing.pos_cnum then b1 else b2 in
    let e = if e2.Lexing.pos_cnum < e1.Lexing.pos_cnum then e1 else e2 in
    let pos_loc = (b, e) in
    { p1 with pos_loc }

  let format_short fmt pos =
    let s, _e = pos.pos_loc in
    Format.fprintf fmt "%s:%d.%d" pos.pos_filename s.Lexing.pos_lnum
      (s.Lexing.pos_cnum - s.Lexing.pos_bol + 1)

  let format_gnu fmt pos =
    let s, e = pos.pos_loc in
    if s.Lexing.pos_lnum = e.Lexing.pos_lnum then
      Format.fprintf fmt "%s:%d.%d-%d" pos.pos_filename s.Lexing.pos_lnum
        (s.Lexing.pos_cnum - s.Lexing.pos_bol + 1)
        (e.Lexing.pos_cnum - e.Lexing.pos_bol)
    else
      Format.fprintf fmt "%s:%d.%d-%d.%d" pos.pos_filename s.Lexing.pos_lnum
        (s.Lexing.pos_cnum - s.Lexing.pos_bol + 1) e.Lexing.pos_lnum
        (e.Lexing.pos_cnum - e.Lexing.pos_bol)

  let format = format_short

  let none = make "" (Lexing.dummy_pos, Lexing.dummy_pos) { sofst = 0; eofst = 0 }

  let without x = Mark (x, none)

  let mark x pos = Mark (x, pos)

  let unmark = function Mark (x, _) -> x

  let get = function Mark (_, pos) -> pos

  let to_couple = function Mark (x, pos) -> (x, pos)

  let map f = function Mark (x, pos) -> Mark (f x, pos)

  let same x = function Mark (_, pos) -> Mark (x, pos)

  let unmark_option = function None -> None | Some marked -> Some (unmark marked)

  let get_start_line pos =
    let s, _e = pos.pos_loc in
    s.Lexing.pos_lnum

  let get_start_column pos =
    let s, _e = pos.pos_loc in
    s.Lexing.pos_cnum - s.Lexing.pos_bol + 1

  let get_end_line pos =
    let _s, e = pos.pos_loc in
    e.Lexing.pos_lnum

  let get_end_column pos =
    let _s, e = pos.pos_loc in
    e.Lexing.pos_cnum - e.Lexing.pos_bol + 1

  let get_file pos = pos.pos_filename

  let indent_number s =
    try
      let rec aux i = if s.[i] = ' ' then aux (i + 1) else i in
      aux 0
    with Invalid_argument _ -> String.length s

  (* JavaScript-safe implementations without file I/O *)
  let extract_text_exact_loc _pos _file = None

  let retrieve_loc_text pos =
    Printf.sprintf "No file content available in JavaScript environment (%s:%d)"
      (get_file pos) (get_start_line pos)
end

module Errors = struct
  exception
    StructuredError of
      (string * (string option * Pos.t) list * (unit -> unit) option)

  let format_structured_error fmt ((msg, pos_list) : string * (string option * Pos.t) list) =
    Format.fprintf fmt "%s%s%s%s" msg
      (if List.length pos_list = 0 then "" else "\n\n")
      (String.concat "\n\n"
         (List.map
            (fun (msg_opt, pos) ->
              Printf.sprintf "%s%s"
                (match msg_opt with None -> "" | Some msg -> msg ^ "\n")
                (Pos.retrieve_loc_text pos))
            pos_list))
      (if List.length pos_list = 0 then "" else "\n")

  let format_structured_error_gnu_format fmt ((msg, pos_list) : string * (string option * Pos.t) list) =
    if pos_list = [] then Format.fprintf fmt "%s\n" msg
    else
      Format.pp_print_list
        ~pp_sep:(fun fmt () -> Format.pp_print_newline fmt ())
        (fun fmt (pos_msg, pos) ->
          Format.fprintf fmt "%a: %s %a\n" Pos.format_gnu pos msg
            (fun fmt pos_msg ->
              match pos_msg with
              | None -> ()
              | Some pos_msg -> Format.fprintf fmt "[%s]" pos_msg)
            pos_msg)
        fmt pos_list

  let raise_spanned_error (msg : string) ?(span_msg : string option) (span : Pos.t) : 'a =
    raise (StructuredError (msg, [ (span_msg, span) ], None))

  let raise_multispanned_error (msg : string) (spans : (string option * Pos.t) list) =
    raise (StructuredError (msg, spans, None))

  let raise_error (msg : string) : 'a = raise (StructuredError (msg, [], None))

  let raise_spanned_error_with_continuation (msg : string)
      ?(span_msg : string option) (span : Pos.t) (kont : unit -> unit) : 'a =
    raise (StructuredError (msg, [ (span_msg, span) ], Some kont))

  let print_spanned_warning (msg : string) ?(span_msg : string option) (span : Pos.t) : unit =
    Printf.printf "Warning: %s\n%!" msg

  let print_multispanned_warning (msg : string) (_spans : (string option * Pos.t) list) =
    Printf.printf "Warning: %s\n%!" msg
end