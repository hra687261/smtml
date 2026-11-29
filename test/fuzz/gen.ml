(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml
open Crowbar
open Crowbar.Syntax
module Bv32 = Op.Bv (Typed.Bitv32)
module Bv64 = Op.Bv (Typed.Bitv64)

let one_of l = choose (List.map const l)

let unop ops x =
  let+ op = one_of ops
  and+ x in
  op x

let binop ops x =
  let+ op = one_of ops
  and+ x
  and+ y = x in
  op x y

let ite cond x =
  let+ c = cond
  and+ t = x
  and+ e = x in
  Typed.Bool.ite c t e

(* [alts] only keeps the alternatives whose condition holds. *)
let alts l =
  choose_ (List.filter_map (fun (b, g, w) -> if b then Some (g, w) else None) l)

let small_int =
  let+ n = range 17 in
  n - 8

let int_lit =
  let+ n = choose [ small_int; int ] in
  Typed.Int.v (Z.of_int n)

let nonzero_int_lit =
  let+ n = small_int in
  Typed.Int.v (Z.of_int (if n = 0 then 1 else n))

let real_lit =
  let+ n = small_int
  and+ d = range ~min:1 4 in
  Typed.Real.v (Float.of_int n /. Float.of_int d)

let nonzero_real_lit =
  let+ n = range ~min:1 8
  and+ d = range ~min:1 4 in
  Typed.Real.v (Float.of_int n /. Float.of_int d)

let string_lit =
  let+ chars = list (one_of [ 'a'; 'b'; 'c' ]) in
  Typed.String.v (Stdlib.String.of_seq (List.to_seq chars))

(* [make state] generates formulas over the symbols of [state]. Generators of
   every sort are defined together as they refer to each other. *)
let rec make (state : State.t) =
  let { Theory.int = int_arith
      ; real = real_arith
      ; bv
      ; fp
      ; arrays
      ; strings
      ; quantifiers
      } =
    state.features
  in
  let has_int = int_arith <> No in
  let has_real = real_arith <> No in
  let rec bool =
    lazy
      (let bool = unlazy bool in
       let int = unlazy int_ in
       let real = unlazy real_ in
       let bv32 = unlazy bv32 in
       let bv64 = unlazy bv64 in
       let f32 = unlazy f32 in
       let f64 = unlazy f64 in
       let string = unlazy string in
       let array = unlazy array in
       alts
         [ (true, one_of Typed.Bool.[ true_; false_ ], 1)
         ; (true, one_of state.bools, 10)
         ; (true, unop Op.Bool.unops bool, 20)
         ; (true, binop Op.Bool.binops bool, 40)
         ; (true, binop [ Typed.Bool.eq ] bool, 5)
         ; (true, ite bool bool, 5)
         ; (has_int, binop Op.Int.cmps int, 20)
         ; (has_real, binop Op.Real.cmps real, 20)
         ; (bv, binop Bv32.cmps bv32, 20)
         ; (bv, binop Bv64.cmps bv64, 10)
         ; (bv, unop [ Typed.Bitv32.to_bool ] bv32, 2)
         ; (fp, binop Op.Float32.cmps f32, 15)
         ; (fp, unop Op.Float32.preds f32, 5)
         ; (fp, binop Op.Float64.cmps f64, 15)
         ; (fp, unop Op.Float64.preds f64, 5)
         ; (strings, binop Op.String.cmps string, 20)
         ; (arrays, binop [ Typed.Bool.eq ] array, 5)
         ; (quantifiers, quantifier state, 5)
         ] )
  and int_ =
    lazy
      (let int = unlazy int_ in
       let scale =
         let+ op = one_of Op.Int.by_literal
         and+ x = int
         and+ k = nonzero_int_lit in
         op x k
       in
       let pow =
         let+ x = int
         and+ k = range 4 in
         Typed.Int.pow x (Typed.Int.v (Z.of_int k))
       in
       let index_of =
         let+ s = unlazy string
         and+ sub = unlazy string
         and+ pos = int in
         Typed.String.index_of s ~sub ~pos
       in
       alts
         [ (true, one_of state.ints, 10)
         ; (true, int_lit, 5)
         ; (true, unop Op.Int.linear_unops int, 10)
         ; (true, binop Op.Int.linear_binops int, 30)
         ; (true, scale, 10)
         ; (true, ite (unlazy bool) int, 5)
         ; (int_arith = Nonlinear, binop Op.Int.nonlinear_binops int, 20)
         ; (int_arith = Nonlinear, pow, 5)
         ; (has_real, unop [ Typed.Real.to_int ] (unlazy real_), 3)
         ; ( strings
           , unop Typed.String.[ length; to_code; to_int ] (unlazy string)
           , 5 )
         ; (strings, index_of, 3)
         ] )
  and real_ =
    lazy
      (let real = unlazy real_ in
       let scale =
         let+ op = one_of Op.Real.by_literal
         and+ x = real
         and+ k = nonzero_real_lit in
         op x k
       in
       alts
         [ (true, one_of state.reals, 10)
         ; (true, real_lit, 5)
         ; (true, unop Op.Real.linear_unops real, 10)
         ; (true, binop Op.Real.linear_binops real, 30)
         ; (true, scale, 10)
         ; (true, ite (unlazy bool) real, 5)
         ; (real_arith = Nonlinear, binop Op.Real.nonlinear_binops real, 20)
         ; (has_int, unop [ Typed.Int.to_real ] (unlazy int_), 3)
         ] )
  and bv32 =
    lazy
      (let bv32 = unlazy bv32 in
       let lit =
         let+ n = int32 in
         Typed.Bitv32.of_int32 n
       in
       let rotate =
         let+ op = one_of Bv32.rotates
         and+ n = choose [ small_int; Crowbar.int ]
         and+ x = bv32 in
         op n x
       in
       (* Splits two vectors in halves and puts back two of the halves together.
          The 16-bit halves exercise [extract], [concat] and the extensions. *)
       let halves =
         let+ x = bv32
         and+ y = bv32
         and+ op =
           one_of
             [ (fun (hi : Typed.bitv16 Typed.expr) lo ->
                 Typed.Bitv16.concat hi lo )
             ; (fun hi _ -> Typed.Bitv16.zero_extend 16 hi)
             ; (fun _ lo -> Typed.Bitv16.sign_extend 16 lo)
             ]
         in
         op
           (Typed.Bitv32.extract x ~high:31 ~low:16)
           (Typed.Bitv32.extract y ~high:15 ~low:0)
       in
       let of_float =
         let+ op =
           one_of
             Typed.Bitv32.
               [ Typed.Float32.to_bv
               ; reinterpret_f32
               ; trunc_sat_f32_s
               ; trunc_sat_f32_u
               ]
         and+ x = unlazy f32 in
         op x
       in
       let select =
         let+ a = unlazy array
         and+ i = bv32 in
         Typed.Arrays.select a i
       in
       alts
         [ (true, one_of state.bv32s, 10)
         ; (true, lit, 5)
         ; (true, unop Bv32.unops bv32, 10)
         ; (true, binop Bv32.binops bv32, 30)
         ; (true, binop Bv32.shifts bv32, 10)
         ; (true, rotate, 5)
         ; (true, halves, 5)
         ; (true, unop [ Typed.Bitv32.of_bool ] (unlazy bool), 2)
         ; (true, ite (unlazy bool) bv32, 5)
         ; (true, unop [ Typed.Bitv32.wrap_i64 ] (unlazy bv64), 3)
         ; (fp, of_float, 5)
         ; (arrays, select, 5)
         ] )
  and bv64 =
    lazy
      (let bv64 = unlazy bv64 in
       let bv32 = unlazy bv32 in
       let lit =
         let+ n = int64 in
         Typed.Bitv64.of_int64 n
       in
       let of_bv32 =
         let+ op =
           one_of
             [ Typed.Bitv64.extend_i32_s
             ; Typed.Bitv64.extend_i32_u
             ; (fun x -> Typed.Bitv32.zero_extend 32 x)
             ]
         and+ x = bv32 in
         op x
       in
       let concat =
         let+ x = bv32
         and+ y = bv32 in
         (Typed.Bitv32.concat x y : Typed.Bitv64.t)
       in
       let of_float =
         let+ op =
           one_of
             Typed.Bitv64.
               [ Typed.Float64.to_bv
               ; reinterpret_f64
               ; trunc_sat_f64_s
               ; trunc_sat_f64_u
               ]
         and+ x = unlazy f64 in
         op x
       in
       alts
         [ (true, one_of state.bv64s, 10)
         ; (true, lit, 5)
         ; (true, unop Bv64.unops bv64, 10)
         ; (true, binop Bv64.binops bv64, 30)
         ; (true, binop Bv64.shifts bv64, 10)
         ; (true, of_bv32, 5)
         ; (true, concat, 5)
         ; (true, ite (unlazy bool) bv64, 5)
         ; (fp, of_float, 5)
         ] )
  and f32 =
    lazy
      (let f32 = unlazy f32 in
       let lit =
         let+ x = float in
         Typed.Float32.of_float x
       in
       let of_bv =
         let+ op =
           one_of
             Typed.Float32.[ convert_i32_s; convert_i32_u; reinterpret_i32 ]
         and+ x = unlazy bv32 in
         op x
       in
       let of_bv64 =
         let+ op = one_of Typed.Float32.[ convert_i64_s; convert_i64_u ]
         and+ x = unlazy bv64 in
         op x
       in
       alts
         [ (true, one_of state.f32s, 10)
         ; (true, lit, 5)
         ; (true, unop Op.Float32.unops f32, 10)
         ; (true, binop Op.Float32.binops f32, 30)
         ; (true, ite (unlazy bool) f32, 5)
         ; (true, unop [ Typed.Float32.demote_f64 ] (unlazy f64), 3)
         ; (bv, of_bv, 5)
         ; (bv, of_bv64, 3)
         ] )
  and f64 =
    lazy
      (let f64 = unlazy f64 in
       let lit =
         let+ x = float in
         Typed.Float64.of_float x
       in
       let of_bv32 =
         let+ op = one_of Typed.Float64.[ convert_i32_s; convert_i32_u ]
         and+ x = unlazy bv32 in
         op x
       in
       let of_bv64 =
         let+ op =
           one_of
             Typed.Float64.[ convert_i64_s; convert_i64_u; reinterpret_i64 ]
         and+ x = unlazy bv64 in
         op x
       in
       alts
         [ (true, one_of state.f64s, 10)
         ; (true, lit, 5)
         ; (true, unop Op.Float64.unops f64, 10)
         ; (true, binop Op.Float64.binops f64, 30)
         ; (true, ite (unlazy bool) f64, 5)
         ; (true, unop [ Typed.Float64.promote_f32 ] (unlazy f32), 3)
         ; (bv, of_bv32, 5)
         ; (bv, of_bv64, 3)
         ] )
  and string =
    lazy
      (let string = unlazy string in
       let int = unlazy int_ in
       let concat =
         let+ x = string
         and+ y = string in
         Typed.String.concat [ x; y ]
       in
       let at =
         let+ s = string
         and+ pos = int in
         Typed.String.at s ~pos
       in
       let sub =
         let+ s = string
         and+ pos = int
         and+ len = int in
         Typed.String.sub s ~pos ~len
       in
       let replace =
         let+ op = one_of Op.String.replaces
         and+ s = string
         and+ pattern = string
         and+ with_ = string in
         op s ~pattern ~with_
       in
       alts
         [ (true, one_of state.strings, 10)
         ; (true, string_lit, 5)
         ; (true, concat, 20)
         ; (true, replace, 5)
         ; (true, ite (unlazy bool) string, 5)
         ; (has_int, at, 5)
         ; (has_int, sub, 5)
         ; (has_int, unop Typed.String.[ of_int; of_code ] int, 3)
         ] )
  and array =
    lazy
      (let array = unlazy array in
       let bv32 = unlazy bv32 in
       let store =
         let+ a = array
         and+ i = bv32
         and+ v = bv32 in
         Typed.Arrays.store a i v
       in
       let const =
         let+ v = bv32 in
         Typed.Arrays.const Typed.Types.(Typed.Arrays.ty bitv32 bitv32) v
       in
       alts
         [ (true, one_of state.arrays, 10)
         ; (true, store, 20)
         ; (true, const, 2)
         ; (true, ite (unlazy bool) array, 5)
         ] )
  in
  unlazy bool

(* Binds between one and three variables of possibly different sorts. *)
and quantifier state =
  let sort = one_of (State.sorts state) in
  let* binder = one_of [ Expr.forall; Expr.exists ]
  and+ sorts =
    let+ s = sort
    and+ s' = option sort
    and+ s'' = option sort in
    s :: List.filter_map Fun.id [ s'; s'' ]
  in
  let state, vars = List.fold_left_map State.bind state sorts in
  let+ body = make state in
  Typed.Unsafe.wrap (binder vars (Typed.Unsafe.unwrap body))

let expr logic =
  let gen =
    let* logic in
    let* state = State.gen logic in
    make state
  in
  with_printer Typed.Bool.pp gen
