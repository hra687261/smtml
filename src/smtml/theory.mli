(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Theories supported by each solver.

    Logics and solvers are indexed by the theory features they use or
    support, as polymorphic variants: a logic by exactly its features, a
    solver by an upper bound of the ones it supports. The type checker then
    rejects using a solver for a logic it does not fully support, e.g. adding
    {!bitwuzla} to the solvers of {!QF_LIA}:
    {v The first variant type does not allow tag(s) `Lia v} *)

(** {1 Features} *)

(** Features are finer than SMT-LIB theories where backends differ:
    - [`Bool]: booleans, always available
    - [`Lia], [`Nia]: linear and non-linear integer arithmetic
    - [`Lra], [`Nra]: linear and non-linear real arithmetic
    - [`Real_to_int]: conversion from reals to integers
    - [`Bv]: SMT-LIB bitvectors
    - [`Bv_ext]: rotations by a non-constant amount
    - [`Fp]: floating-point numbers
    - [`Array]: arrays
    - [`Const_array]: constant arrays
    - [`String]: strings
    - [`String_order]: lexicographic comparison of strings
    - [`Quant]: quantifiers *)
type feature =
  [ `Bool
  | `Lia
  | `Nia
  | `Lra
  | `Nra
  | `Real_to_int
  | `Bv
  | `Bv_ext
  | `Fp
  | `Array
  | `Const_array
  | `String
  | `String_order
  | `Quant
  ]

(** {1 Logics} *)

(** A logic, indexed by its features. *)
type _ t =
  | QF_BOOL : [ `Bool ] t
  | QF_LIA : [ `Bool | `Lia ] t
  | LIA : [ `Bool | `Lia | `Quant ] t
  | QF_NIA : [ `Bool | `Lia | `Nia ] t
  | QF_LRA : [ `Bool | `Lra ] t
  | QF_BV : [ `Bool | `Bv ] t
  | QF_ABV : [ `Bool | `Bv | `Array ] t
  | QF_FP : [ `Bool | `Fp ] t
  | QF_BVFP : [ `Bool | `Bv | `Fp ] t
  | QF_SLIA : [ `Bool | `Lia | `String ] t
  | ALL : feature t

type any = Any : _ t -> any

(** Every logic. *)
val all : any list

val pp : _ t Fmt.t

(** {1 Solvers} *)

(** A solver supporting at most the features ['f]. *)
type 'f solver

val solver_type : _ solver -> Solver_type.t

val z3 : [< feature ] solver

val bitwuzla :
  [< `Bool | `Bv | `Bv_ext | `Fp | `Array | `Const_array | `Quant ] solver

(** Alt-Ergo crashes on arrays indexed by bitvectors. *)
val alt_ergo : [< `Bool | `Lia | `Nia | `Lra | `Nra | `Bv | `Quant ] solver

val cvc5 :
  [< `Bool
  | `Lia
  | `Nia
  | `Lra
  | `Nra
  | `Real_to_int
  | `Bv
  | `Fp
  | `Array
  | `String
  | `Quant
  ]
  solver

val colibri2 : [< `Bool | `Lia | `Lra | `Bv | `Fp | `Array | `Quant ] solver

(** SMTZilla can pick z3 or Bitwuzla for any query, so it supports what both
    support. *)
val smtzilla :
  [< `Bool | `Bv | `Bv_ext | `Fp | `Array | `Const_array | `Quant ] solver

(** [solvers logic] are the solvers supporting [logic]. *)
val solvers : 'f t -> 'f solver list
