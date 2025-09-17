(* Virtual CLI interface for cross-platform compilation *)

(** Core types needed by the interpreter *)

type value_sort =
  | RegularFloat
  | MPFR of int  (** bitsize of the floats *)
  | BigInt of int  (** precision of the fixed point *)
  | Interval
  | Rational

type round_ops =
  | RODefault
  | ROMulti
  | ROMainframe of int  (** size of type long, either 32 or 64 *)

(** Essential configuration values *)
val comparison_error_margin : float ref

(** Essential printing functions *)
val error_print : ('a, Format.formatter, unit, unit) format4 -> 'a

val debug_print :
  ?endline:string -> ('a, Format.formatter, unit, unit) format4 -> 'a

val warning_print : ('a, Format.formatter, unit, unit) format4 -> 'a

(** Utility formatting *)
val format_with_style :
  ANSITerminal.style list -> ('a, unit, string) format -> 'a

val add_prefix_to_each_line : string -> (int -> string) -> string