(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Regression tests for z3 crashes found by the fuzzer. *)

open Smtml
module Z3 = Solver.Batch (Z3_mappings)

(* Integer powers used to be real-valued, and could not be used where an
   integer is expected. *)
let () =
  let i = Typed.Int.symbol (Symbol.make_const Ty_int "i") in
  let s = Typed.String.symbol (Symbol.make_const Ty_str "s") in
  let len = Typed.Int.pow i (Typed.Int.v (Z.of_int 2)) in
  let expr = Typed.String.eq s (Typed.String.sub s ~pos:i ~len) in
  let solver = Z3.create () in
  assert (Z3.check solver [ Typed.Unsafe.unwrap expr ] = `Sat)
