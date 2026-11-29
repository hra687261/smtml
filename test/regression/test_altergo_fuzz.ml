(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Regression tests for Alt-Ergo crashes found by the fuzzer. *)

open Smtml
module Altergo = Solver.Batch (Altergo_mappings)

let check expr =
  let solver = Altergo.create () in
  Altergo.check solver [ Typed.Unsafe.unwrap expr ]

(* Negative rotation amounts used to be passed as is to the solver, which only
   accepts non-negative ones. *)
let () =
  let x = Typed.Bitv32.symbol (Symbol.make_const (Ty_bitv 32) "x") in
  let rotl = Typed.Bitv32.rotate_left (-504963651) x in
  let rotr = Typed.Bitv32.rotate_right (-1) x in
  assert (check (Typed.Bitv32.lt rotl x) = `Sat);
  assert (check (Typed.Bitv32.ne rotr rotr) = `Unsat)

(* Unconstrained constants used to be given abstract values in the model, which
   could not be converted back. *)
let () =
  let b = Typed.Bool.symbol (Symbol.make_const Ty_bool "b") in
  let c = Typed.Bool.symbol (Symbol.make_const Ty_bool "c") in
  let solver = Altergo.create () in
  let expr = Typed.Bool.or_ b (Typed.Bool.or_ c (Typed.Bool.not c)) in
  match
    Altergo.get_sat_model solver (Expr.Set.singleton (Typed.Unsafe.unwrap expr))
  with
  | `Model _ -> ()
  | `Unsat | `Unknown -> assert false

(* Building the model of a quantified formula used to fail. *)
let () =
  let x = Typed.Int.symbol (Symbol.make_const Ty_int "x") in
  let v = Typed.var Typed.Types.int "v" in
  let expr = Typed.Bool.exists [ v ] (Typed.Int.eq v x) in
  let solver = Altergo.create () in
  assert (Altergo.check solver [ Typed.Unsafe.unwrap expr ] = `Sat);
  assert (Option.is_some (Altergo.model solver))
