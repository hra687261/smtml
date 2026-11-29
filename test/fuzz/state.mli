(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Symbols available when generating a formula. *)

open Smtml

type bv32_array = (Typed.bitv32, Typed.bitv32) Typed.Arrays.array Typed.expr

(** Sorts of the variables a quantifier can bind. *)
type sort =
  | Bool
  | Int
  | Real
  | Bv32
  | Bv64
  | F32
  | F64
  | String

(** The pool of a sort is non-empty if [features] allows the sort, and empty
    otherwise. Pools contain constants, and the variables bound by the enclosing
    quantifiers. *)
type t = private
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
  ; bound : int  (** Number of variables bound so far. *)
  }

val gen : Theory.t -> t Crowbar.gen

(** The sorts a quantifier may bind in this state. *)
val sorts : t -> sort list

(** [bind state sort] creates a fresh variable of sort [sort] and makes it
    available in the returned state. *)
val bind : t -> sort -> t * Expr.t
