(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Operators the generator picks from, grouped by signature. *)

open Smtml

module Bool : sig
  val unops : (Typed.Bool.t -> Typed.Bool.t) list

  val binops : (Typed.Bool.t -> Typed.Bool.t -> Typed.Bool.t) list
end

module Int : sig
  (** Operators of linear integer arithmetic. *)
  val linear_unops : (Typed.Int.t -> Typed.Int.t) list

  val linear_binops : (Typed.Int.t -> Typed.Int.t -> Typed.Int.t) list

  (** Operators whose second argument must be a non-zero literal to stay linear.
  *)
  val by_literal : (Typed.Int.t -> Typed.Int.t -> Typed.Int.t) list

  val nonlinear_binops : (Typed.Int.t -> Typed.Int.t -> Typed.Int.t) list

  val cmps : (Typed.Int.t -> Typed.Int.t -> Typed.Bool.t) list
end

module Real : sig
  val linear_unops : (Typed.Real.t -> Typed.Real.t) list

  val linear_binops : (Typed.Real.t -> Typed.Real.t -> Typed.Real.t) list

  val by_literal : (Typed.Real.t -> Typed.Real.t -> Typed.Real.t) list

  val nonlinear_binops : (Typed.Real.t -> Typed.Real.t -> Typed.Real.t) list

  val cmps : (Typed.Real.t -> Typed.Real.t -> Typed.Bool.t) list
end

module Bv (B : Typed.Bitv.S) : sig
  val unops : (B.t -> B.t) list

  val binops : (B.t -> B.t -> B.t) list

  (** Shifts, with amounts kept smaller than the width. *)
  val shifts : (B.t -> B.t -> B.t) list

  val rotates : (int -> B.t -> B.t) list

  val cmps : (B.t -> B.t -> Typed.Bool.t) list
end

module Float32 : sig
  val unops : (Typed.Float32.t -> Typed.Float32.t) list

  val binops : (Typed.Float32.t -> Typed.Float32.t -> Typed.Float32.t) list

  val cmps : (Typed.Float32.t -> Typed.Float32.t -> Typed.Bool.t) list

  val preds : (Typed.Float32.t -> Typed.Bool.t) list
end

module Float64 : sig
  val unops : (Typed.Float64.t -> Typed.Float64.t) list

  val binops : (Typed.Float64.t -> Typed.Float64.t -> Typed.Float64.t) list

  val cmps : (Typed.Float64.t -> Typed.Float64.t -> Typed.Bool.t) list

  val preds : (Typed.Float64.t -> Typed.Bool.t) list
end

module String : sig
  val cmps : (Typed.String.t -> Typed.String.t -> Typed.Bool.t) list

  val replaces :
    (   Typed.String.t
     -> pattern:Typed.String.t
     -> with_:Typed.String.t
     -> Typed.String.t )
    list
end
