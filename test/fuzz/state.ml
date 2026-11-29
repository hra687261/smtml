(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml
open Crowbar.Syntax

type bv32_array = (Typed.bitv32, Typed.bitv32) Typed.Arrays.array Typed.expr

type sort =
  | Bool
  | Int
  | Real
  | Bv32
  | Bv64
  | F32
  | F64
  | String

type t =
  { features : Theory.features
  ; bools : Typed.Bool.t list
  ; ints : Typed.Int.t list
  ; reals : Typed.Real.t list
  ; bv32s : Typed.Bitv32.t list
  ; bv64s : Typed.Bitv64.t list
  ; f32s : Typed.Float32.t list
  ; f64s : Typed.Float64.t list
  ; strings : Typed.String.t list
  ; arrays : bv32_array list
  ; bound : int
  }

let letter =
  let+ i = Crowbar.range 26 in
  Char.chr (Char.code 'A' + i)

(* Names are prefixed by their sort, so that two constants of different sorts
   never share a name. *)
let names prefix =
  let name =
    let+ c1 = letter
    and+ c2 = Crowbar.option letter in
    match c2 with
    | None -> Fmt.str "%s%c" prefix c1
    | Some c2 -> Fmt.str "%s%c%c" prefix c1 c2
  in
  Crowbar.list1 name

let pool enabled prefix mk =
  if enabled then
    let+ names = names prefix in
    List.sort_uniq String.compare names |> List.map mk
  else Crowbar.const []

let gen logic =
  let features = Theory.features logic in
  let { Theory.int; real; bv; fp; arrays; strings; quantifiers = _ } =
    features
  in
  let+ bools = pool true "b" (Typed.const Typed.Types.bool)
  and+ ints = pool (int <> No) "i" (Typed.const Typed.Types.int)
  and+ reals = pool (real <> No) "r" (Typed.const Typed.Types.real)
  and+ bv32s = pool bv "x" (Typed.const Typed.Types.bitv32)
  and+ bv64s = pool bv "y" (Typed.const Typed.Types.bitv64)
  and+ f32s = pool fp "f" (Typed.const Typed.Types.float32)
  and+ f64s = pool fp "d" (Typed.const Typed.Types.float64)
  and+ strings = pool strings "s" (Typed.const Typed.Types.string)
  and+ arrays =
    pool arrays "a"
      (Typed.Arrays.symbol Typed.Types.(Typed.Arrays.ty bitv32 bitv32))
  in
  { features
  ; bools
  ; ints
  ; reals
  ; bv32s
  ; bv64s
  ; f32s
  ; f64s
  ; strings
  ; arrays
  ; bound = 0
  }

let sorts { features = { int; real; bv; fp; strings; _ }; _ } =
  List.concat
    [ [ Bool ]
    ; (if int <> No then [ Int ] else [])
    ; (if real <> No then [ Real ] else [])
    ; (if bv then [ Bv32; Bv64 ] else [])
    ; (if fp then [ F32; F64 ] else [])
    ; (if strings then [ String ] else [])
    ]

let bind state sort =
  (* Bound variables live in their own namespace, but we still give them names
     that cannot clash with constants to keep printed formulas readable. *)
  let name = Fmt.str "v%d" state.bound in
  let state = { state with bound = succ state.bound } in
  let var ty = Typed.var ty name in
  let add v l = (v :: l, Typed.Unsafe.unwrap v) in
  match sort with
  | Bool ->
    let bools, v = add (var Typed.Types.bool) state.bools in
    ({ state with bools }, v)
  | Int ->
    let ints, v = add (var Typed.Types.int) state.ints in
    ({ state with ints }, v)
  | Real ->
    let reals, v = add (var Typed.Types.real) state.reals in
    ({ state with reals }, v)
  | Bv32 ->
    let bv32s, v = add (var Typed.Types.bitv32) state.bv32s in
    ({ state with bv32s }, v)
  | Bv64 ->
    let bv64s, v = add (var Typed.Types.bitv64) state.bv64s in
    ({ state with bv64s }, v)
  | F32 ->
    let f32s, v = add (var Typed.Types.float32) state.f32s in
    ({ state with f32s }, v)
  | F64 ->
    let f64s, v = add (var Typed.Types.float64) state.f64s in
    ({ state with f64s }, v)
  | String ->
    let strings, v = add (var Typed.Types.string) state.strings in
    ({ state with strings }, v)
