(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Generators of formulas. *)

(** [expr logic] generates formulas of the logic chosen by [logic]. *)
val expr : Theory.t Crowbar.gen -> Smtml.Typed.Bool.t Crowbar.gen
