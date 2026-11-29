(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

module Bool = struct
  let unops = Typed.Bool.[ not ]

  let binops = Typed.Bool.[ and_; or_; xor; implies ]
end

module Int = struct
  let linear_unops = Typed.Int.[ neg; abs ]

  let linear_binops = Typed.Int.[ add; sub ]

  let by_literal = Typed.Int.[ mul; div; rem; mod_ ]

  let nonlinear_binops = Typed.Int.[ mul; div; rem; mod_ ]

  let cmps = Typed.Int.[ eq; lt; le ]
end

module Real = struct
  let linear_unops = Typed.Real.[ neg ]

  let linear_binops = Typed.Real.[ add; sub ]

  let by_literal = Typed.Real.[ mul; div ]

  let nonlinear_binops = Typed.Real.[ mul; div ]

  let cmps = Typed.Real.[ eq; lt; le ]
end

module Bv (B : Typed.Bitv.S) = struct
  let unops = B.[ neg; lognot; clz; ctz; popcnt ]

  let binops =
    B.
      [ add
      ; sub
      ; mul
      ; div
      ; unsigned_div
      ; rem
      ; unsigned_rem
      ; smod
      ; logand
      ; logor
      ; logxor
      ; ext_rotate_left
      ; ext_rotate_right
      ]

  (* smtml's evaluator reduces shift amounts modulo the width, as Wasm does,
     while the solvers follow SMT-LIB and shift every bit out. Amounts are kept
     in range so that this known divergence does not hide other bugs. *)
  let shifts =
    let mask =
      match Typed.Types.to_ty B.ty with
      | Ty_bitv width -> B.of_int (width - 1)
      | _ -> assert false
    in
    List.map
      (fun shift x amount -> shift x (B.logand amount mask))
      B.[ shl; ashr; lshr ]

  let rotates = B.[ rotate_left; rotate_right ]

  let cmps = B.[ eq; ne; lt; lt_u; le; le_u ]
end

module Float32 = struct
  let unops = Typed.Float32.[ neg; abs; sqrt; ceil; floor; trunc; nearest ]

  let binops = Typed.Float32.[ add; sub; mul; div; min; max; rem; copy_sign ]

  let cmps = Typed.Float32.[ eq; ne; lt; le ]

  let preds =
    Typed.Float32.
      [ is_normal
      ; is_subnormal
      ; is_negative
      ; is_positive
      ; is_infinite
      ; is_zero
      ; is_nan
      ]
end

module Float64 = struct
  let unops = Typed.Float64.[ neg; abs; sqrt; ceil; floor; trunc; nearest ]

  let binops = Typed.Float64.[ add; sub; mul; div; min; max; rem; copy_sign ]

  let cmps = Typed.Float64.[ eq; ne; lt; le ]

  let preds =
    Typed.Float64.
      [ is_normal
      ; is_subnormal
      ; is_negative
      ; is_positive
      ; is_infinite
      ; is_zero
      ; is_nan
      ]
end

module String = struct
  let cmps =
    Typed.String.
      [ eq
      ; lt
      ; le
      ; (fun s sub -> contains s ~sub)
      ; (fun s prefix -> is_prefix s ~prefix)
      ; (fun s suffix -> is_suffix s ~suffix)
      ]

  let replaces = Typed.String.[ replace; replace_all ]
end
