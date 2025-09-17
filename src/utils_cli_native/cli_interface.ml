(* Native CLI implementation using utils_cli *)

(* Re-export types from the actual CLI module *)
type value_sort = Utils_cli.Cli.value_sort =
  | RegularFloat
  | MPFR of int
  | BigInt of int
  | Interval
  | Rational

type round_ops = Utils_cli.Cli.round_ops =
  | RODefault
  | ROMulti
  | ROMainframe of int

(* Forward configuration values *)
let comparison_error_margin = Utils_cli.Cli.comparison_error_margin

(* Forward printing functions *)
let error_print = Utils_cli.Cli.error_print

let debug_print = Utils_cli.Cli.debug_print

let warning_print = Utils_cli.Cli.warning_print

(* Forward utility functions *)
let format_with_style = Utils_cli.Cli.format_with_style

let add_prefix_to_each_line = Utils_cli.Cli.add_prefix_to_each_line