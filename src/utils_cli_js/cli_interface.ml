(* JavaScript CLI implementation with safe defaults *)

(* Re-export types with same structure *)
type value_sort =
  | RegularFloat
  | MPFR of int
  | BigInt of int
  | Interval
  | Rational

type round_ops =
  | RODefault
  | ROMulti
  | ROMainframe of int

(* Safe defaults for JavaScript environment *)
let comparison_error_margin = ref 0.0001

(* JavaScript-safe printing functions *)
let error_print fmt =
  Printf.ksprintf (fun s ->
    Js_of_ocaml.Js.Unsafe.meth_call
      (Js_of_ocaml.Js.Unsafe.global##.console)
      "error" [| Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.string s) |];
    ()
  ) fmt

let debug_print ?(endline="\n") fmt =
  Printf.ksprintf (fun s ->
    Js_of_ocaml.Js.Unsafe.meth_call
      (Js_of_ocaml.Js.Unsafe.global##.console)
      "log" [| Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.string (s ^ endline)) |];
    ()
  ) fmt

let warning_print fmt =
  Printf.ksprintf (fun s ->
    Js_of_ocaml.Js.Unsafe.meth_call
      (Js_of_ocaml.Js.Unsafe.global##.console)
      "warn" [| Js_of_ocaml.Js.Unsafe.inject (Js_of_ocaml.Js.string s) |];
    ()
  ) fmt

(* Simplified utility functions for JavaScript *)
let format_with_style _styles fmt =
  Printf.sprintf fmt

let add_prefix_to_each_line msg prefix =
  let lines = String.split_on_char '\n' msg in
  String.concat "\n" (List.mapi (fun i line -> prefix i ^ line) lines)