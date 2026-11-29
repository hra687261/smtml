(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Logics the fuzzer generates formulas in. *)

type t =
  | QF_BOOL
  | QF_LIA
  | LIA
  | QF_NIA
  | QF_LRA
  | QF_BV
  | QF_ABV
  | QF_FP
  | QF_BVFP
  | QF_SLIA
  | ALL

(** Arithmetic fragment of a numeric sort. *)
type arith =
  | No
  | Linear
  | Nonlinear

(** What a logic allows in its formulas. *)
type features =
  { int : arith
  ; real : arith
  ; bv : bool
  ; fp : bool
  ; arrays : bool
  ; strings : bool
  ; quantifiers : bool
  }

val all : t list

val features : t -> features

val to_string : t -> string

val pp : t Fmt.t

(** Picks a logic uniformly. *)
val gen : t Crowbar.gen
