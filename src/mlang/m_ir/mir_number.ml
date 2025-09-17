(* Copyright (C) 2019-2021 Inria, contributor: Denis Merigoux
   <denis.merigoux@inria.fr>

   This program is free software: you can redistribute it and/or modify it under
   the terms of the GNU General Public License as published by the Free Software
   Foundation, either version 3 of the License, or (at your option) any later
   version.

   This program is distributed in the hope that it will be useful, but WITHOUT
   ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
   FOR A PARTICULAR PURPOSE. See the GNU General Public License for more
   details.

   You should have received a copy of the GNU General Public License along with
   this program. If not, see <https://www.gnu.org/licenses/>. *)

module type NumberInterface = sig
  type t

  val format_t : Format.formatter -> t -> unit

  val format_prec_t : int -> int -> Format.formatter -> t -> unit

  val abs : t -> t

  val floor : t -> t

  val ceil : t -> t

  val of_int : Int64.t -> t

  val to_int : t -> Int64.t
  (** Warning: lossy *)

  val of_float : float -> t

  val of_float_input : Com.Var.t -> float -> t

  val to_float : t -> float
  (** Warning: lossy *)

  val zero : unit -> t

  val one : unit -> t

  val ( =. ) : t -> t -> bool

  val ( >=. ) : t -> t -> bool

  val ( >. ) : t -> t -> bool

  val ( <. ) : t -> t -> bool

  val ( <=. ) : t -> t -> bool

  val ( +. ) : t -> t -> t

  val ( -. ) : t -> t -> t

  val ( /. ) : t -> t -> t

  val ( *. ) : t -> t -> t

  val ( %. ) : t -> t -> t

  val min : t -> t -> t

  val max : t -> t -> t

  val is_nan_or_inf : t -> bool

  val is_zero : t -> bool
end

module RegularFloatNumber : NumberInterface = struct
  type t = float

  let format_t fmt f = Format.fprintf fmt "%f" f

  let format_prec_t mi ma fmt f =
    let s = Format.sprintf "%.*f" ma f in
    try
      let v = String.index_from s 0 '.' in
      let b = Bytes.of_string s in
      Bytes.set b v ',';
      let rec aux i =
        let c = Bytes.get b i in
        if (i - v > mi && c = '0') || c = ',' then aux (i - 1)
        else Bytes.to_string (Bytes.sub b 0 (i + 1))
      in
      Format.fprintf fmt "%s" (aux (Bytes.length b - 1))
    with _ -> Format.fprintf fmt "%s" s

  let abs x = Float.abs x

  let floor x = Float.floor x

  let ceil x = Float.ceil x

  let of_int i = Int64.to_float i

  let to_int f = Int64.of_float f

  let of_float f = f

  let of_float_input _ f = f

  let to_float f = f

  let zero () = 0.

  let one () = 1.

  let ( =. ) x y = x = y

  let ( >=. ) x y = x >= y

  let ( >. ) x y = x > y

  let ( <. ) x y = x < y

  let ( <=. ) x y = x <= y

  let ( +. ) x y = x +. y

  let ( -. ) x y = x -. y

  let ( /. ) x y = x /. y

  let ( *. ) x y = x *. y

  let ( %. ) x y = mod_float x y

  let min x y = min x y

  let max x y = max x y

  let is_nan_or_inf x = not (Float.is_finite x)

  let is_zero x = x = 0.
end

let zarith_abs (x : Q.t) : Q.t = Q.abs x

let zarith_floor (x : Q.t) : Q.t =
  let num = Q.num x in
  let den = Q.den x in
  Q.of_bigint (Z.fdiv num den)

let zarith_ceil (x : Q.t) : Q.t =
  let num = Q.num x in
  let den = Q.den x in
  Q.of_bigint (Z.cdiv num den)

module ZarithNumber : NumberInterface = struct
  type t = Q.t

  let format_t fmt f = Format.fprintf fmt "%s" (Q.to_string f)

  let format_prec_t _mi _ma fmt f = format_t fmt f

  let abs (x : t) : t = zarith_abs x

  let floor (x : t) : t = zarith_floor x

  let ceil (x : t) : t = zarith_ceil x

  let of_int i = Q.of_int64 i

  let to_int f = Q.to_int64 f

  let of_float f = Q.of_float f

  let of_float_input _ f = Q.of_float f

  let to_float f = Q.to_float f

  let zero () = Q.zero

  let one () = Q.one

  let ( =. ) x y = Q.equal x y

  let ( >=. ) x y = Q.geq x y

  let ( >. ) x y = Q.gt x y

  let ( <. ) x y = Q.lt x y

  let ( <=. ) x y = Q.leq x y

  let ( +. ) x y = Q.add x y

  let ( -. ) x y = Q.sub x y

  let ( /. ) x y = Q.div x y

  let ( *. ) x y = Q.mul x y

  let ( %. ) x y =
    let d = x /. y in
    let n = if d >=. zero () then floor d else ceil d in
    x -. (n *. y)

  let min x y = if x >. y then y else x

  let max x y = if x >. y then x else y

  let is_zero x = x =. zero ()

  let is_nan_or_inf x = not (Q.is_real x)
end

module IntervalNumber : NumberInterface = struct
  type t = { down : Q.t; up : Q.t }

  let v (x : Q.t) (y : Q.t) : t = { down = x; up = y }

  let format_t fmt f =
    Format.fprintf fmt "[%s;%s]" (Q.to_string f.down) (Q.to_string f.up)

  let format_prec_t _mi _ma fmt f = format_t fmt f

  let abs x =
    let id = zarith_abs x.down in
    let iu = zarith_abs x.up in
    v id iu

  let floor x =
    let id = zarith_floor x.down in
    let iu = zarith_floor x.up in
    v id iu

  let ceil x =
    let id = zarith_ceil x.down in
    let iu = zarith_ceil x.up in
    v id iu

  let of_int i =
    let q = Q.of_int64 i in
    v q q

  let of_float (f : float) =
    let q = Q.of_float f in
    v q q

  let of_float_input (_v : Com.Var.t) (f : float) =
    let q = Q.of_float f in
    v q q

  let to_float (f : t) : float =
    let fd = Q.to_float f.down in
    let fu = Q.to_float f.up in
    if fd = fu then fd
    else
      let prec_diff = fu -. fd in
      let digits = 1 - (Float.to_int @@ Float.log10 prec_diff) in
      Errors.raise_error
        (Format.asprintf
           "Tried to convert interval to float, got two different bounds: \
            [%.*f;%.*f]"
           digits fd digits fu)

  let to_int (f : t) : Int64.t = Int64.of_float (to_float f)

  let zero () = v Q.zero Q.zero

  let one () = v Q.one Q.one

  let ( =. ) x y =
    let outd = Q.equal x.down y.down in
    let outu = Q.equal x.up y.up in
    if outd = outu then outu
    else
      Errors.raise_error
        (Format.asprintf "Tried to compare %a = %a but got inconsistent results"
           format_t x format_t y)

  let ( >=. ) x y =
    let outd = Q.geq x.down y.down in
    let outu = Q.geq x.up y.up in
    if outd = outu then outu
    else
      Errors.raise_error
        (Format.asprintf
           "Tried to compare %a >= %a but got inconsistent results" format_t x
           format_t y)

  let ( >. ) x y =
    let outd = Q.gt x.down y.down in
    let outu = Q.gt x.up y.up in
    if outd = outu then outu
    else
      Errors.raise_error
        (Format.asprintf "Tried to compare %a > %a but got inconsistent results"
           format_t x format_t y)

  let ( <. ) x y =
    let outd = Q.lt x.down y.down in
    let outu = Q.lt x.up y.up in
    if outd = outu then outu
    else
      Errors.raise_error
        (Format.asprintf "Tried to compare %a < %a but got inconsistent results"
           format_t x format_t y)

  let ( <=. ) x y =
    let outd = Q.leq x.down y.down in
    let outu = Q.leq x.up y.up in
    if outd = outu then outu
    else
      Errors.raise_error
        (Format.asprintf
           "Tried to compare %a <= %a but got inconsistent results" format_t x
           format_t y)

  let ( +. ) x y = v (Q.add x.down y.down) (Q.add x.up y.up)

  let ( -. ) x y = v (Q.sub x.down y.down) (Q.sub x.up y.up)

  let ( /. ) x y = v (Q.div x.down y.down) (Q.div x.up y.up)

  let ( *. ) x y = v (Q.mul x.down y.down) (Q.mul x.up y.up)

  let ( %. ) x y =
    let d = x /. y in
    let n = if d >=. zero () then floor d else ceil d in
    x -. (n *. y)

  let min x y = if x >. y then y else x

  let max x y = if x >. y then x else y

  let is_zero x = x =. zero ()

  let is_nan_or_inf x = not (Q.is_real x.down && Q.is_real x.up)
end

module RationalNumber : NumberInterface = struct
  type t = Q.t

  let format_t fmt f = Format.fprintf fmt "%s" (Q.to_string f)

  let format_prec_t _mi _ma fmt f = format_t fmt f

  let abs x = Q.abs x

  let floor x =
    let num = Q.num x in
    let den = Q.den x in
    Q.of_bigint (Z.fdiv num den)

  let ceil x =
    let num = Q.num x in
    let den = Q.den x in
    Q.of_bigint (Z.cdiv num den)

  let of_int i = Q.of_int64 i

  let to_int f = Q.to_int64 f

  let of_float f = Q.of_float f

  let of_float_input _ f = Q.of_float f

  let to_float f = Q.to_float f

  let zero () = Q.zero

  let one () = Q.one

  let ( =. ) x y = Q.equal x y

  let ( >=. ) x y = Q.geq x y

  let ( >. ) x y = Q.gt x y

  let ( <. ) x y = Q.lt x y

  let ( <=. ) x y = Q.leq x y

  let ( +. ) x y = Q.add x y

  let ( -. ) x y = Q.sub x y

  let ( /. ) x y = Q.div x y

  let ( *. ) x y = Q.mul x y

  let ( %. ) x y =
    let d = x /. y in
    let n = if d >=. zero () then floor d else ceil d in
    x -. (n *. y)

  let min x y = if x >. y then y else x

  let max x y = if x >. y then x else y

  let is_zero x = x =. zero ()

  let is_nan_or_inf (x : t) =
    let max = Z.pow (Z.of_int 2) 128 in
    let min = Z.neg max in
    Z.gt (Q.num x) max
    || Z.gt (Q.den x) max
    || Z.lt (Q.num x) min
    || Z.lt (Q.den x) min
end

module BigIntFixedPointNumber (P : sig
  val scaling_factor_bits : int ref
end) : NumberInterface = struct
  type t = Z.t

  let precision_modulo () =
    (* 2 ** P.bit_size_of_int *)
    Z.pow (Z.of_int 2) !P.scaling_factor_bits

  let format_t fmt (f : t) =
    Format.fprintf fmt "%f"
      (Q.to_float
         (Q.div (Q.of_bigint f)
            (Q.of_bigint (precision_modulo ()))))

  let format_prec_t _mi _ma fmt (f : t) = format_t fmt f

  let modf x =
    let int_part, frac_part = Z.div_rem x (precision_modulo ()) in
    let int_part = Z.mul int_part (precision_modulo ()) in
    (frac_part, int_part)

  let abs x = Z.abs x

  let floor x =
    let prec_mod = precision_modulo () in
    Z.mul (Z.fdiv x prec_mod) prec_mod

  let ceil x =
    let prec_mod = precision_modulo () in
    Z.mul (Z.cdiv x prec_mod) prec_mod

  let of_int i = Z.mul (Z.of_int64 i) (precision_modulo ())

  let to_int f =
    let s = Z.to_float (Z.div f (precision_modulo ())) in
    Int64.of_float s

  let of_float (f : float) : t =
    let frac_part, int_part = Float.modf f in
    let frac_part_scaled = frac_part *. Z.to_float (precision_modulo ()) in
    Z.add
      (Z.of_float frac_part_scaled)
      (Z.mul (Z.of_float int_part) (precision_modulo ()))

  let of_float_input _ (f : float) : t = of_float f

  let to_float f =
    let frac_part, int_part = modf f in
    Z.to_float (Z.div int_part (precision_modulo ()))
    +. (Z.to_float frac_part /. Z.to_float (precision_modulo ()))

  let zero () = Z.zero

  let one () = Z.mul Z.one (precision_modulo ())

  let ( =. ) x y = Z.equal x y

  let ( >=. ) x y = Z.geq x y

  let ( >. ) x y = Z.gt x y

  let ( <. ) x y = Z.lt x y

  let ( <=. ) x y = Z.leq x y

  let ( +. ) x y = Z.add x y

  let ( -. ) x y = Z.sub x y

  let ( /. ) x y = Z.div (Z.mul x (precision_modulo ())) y

  let ( *. ) x y = Z.div (Z.mul x y) (precision_modulo ())

  let ( %. ) x y =
    let d = x /. y in
    let n = if d >=. zero () then floor d else ceil d in
    x -. (n *. y)

  let is_zero x = x =. zero ()

  let min x y = if x >. y then y else x

  let max x y = if x >. y then x else y

  let is_nan_or_inf _ = false
end
