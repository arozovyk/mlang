(* Virtual filesystem interface for cross-platform compilation *)

(** Position information without file I/O dependencies *)
module Pos : sig
  type ofst = { sofst : int; eofst : int }

  type t

  val make : string -> Lexing.position * Lexing.position -> ofst -> t

  val make_between : t -> t -> t

  val format_short : Format.formatter -> t -> unit

  val format_gnu : Format.formatter -> t -> unit

  val format : Format.formatter -> t -> unit

  type 'a marked =
    | Mark of 'a * t

  val none : t

  val without : 'a -> 'a marked

  val mark : 'a -> t -> 'a marked

  val unmark : 'a marked -> 'a

  val get : 'a marked -> t

  val to_couple : 'a marked -> 'a * t

  val map : ('a -> 'b) -> 'a marked -> 'b marked

  val same : 'a -> 'b marked -> 'a marked

  val unmark_option : 'a marked option -> 'a option

  val get_start_line : t -> int

  val get_start_column : t -> int

  val get_end_line : t -> int

  val get_end_column : t -> int

  val get_file : t -> string

  val indent_number : string -> int

  (** Platform-specific file operations *)
  val extract_text_exact_loc : t -> string option -> string option

  val retrieve_loc_text : t -> string
end

(** Error handling without file dependencies *)
module Errors : sig
  exception
    StructuredError of
      (string * (string option * Pos.t) list * (unit -> unit) option)

  val format_structured_error :
    Format.formatter -> (string * (string option * Pos.t) list) -> unit

  val format_structured_error_gnu_format :
    Format.formatter -> (string * (string option * Pos.t) list) -> unit

  val raise_spanned_error : string -> ?span_msg:string option -> Pos.t -> 'a

  val raise_multispanned_error :
    string -> (string option * Pos.t) list -> 'a

  val raise_error : string -> 'a

  val raise_spanned_error_with_continuation :
    string -> ?span_msg:string option -> Pos.t -> (unit -> unit) -> 'a

  val print_spanned_warning :
    string -> ?span_msg:string option -> Pos.t -> unit

  val print_multispanned_warning :
    string -> (string option * Pos.t) list -> unit
end