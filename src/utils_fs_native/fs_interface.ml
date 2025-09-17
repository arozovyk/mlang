(* Native filesystem implementation using utils_fs *)

(* Forward Pos module implementation *)
module Pos = struct
  include Utils_fs.Pos

  (* Re-export all types and functions from the native implementation *)
  type ofst = Utils_fs.Pos.ofst = { sofst : int; eofst : int }
  type 'a marked = 'a Utils_fs.Pos.marked = Mark of 'a * t
end

(* Forward Errors module implementation *)
module Errors = struct
  include Utils_fs.Errors

  (* Re-export exception and functions *)
  exception
    StructuredError of
      (string * (string option * Pos.t) list * (unit -> unit) option) =
    Utils_fs.Errors.StructuredError
end