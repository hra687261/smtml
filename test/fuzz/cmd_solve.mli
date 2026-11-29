(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Differential testing of the solvers. *)

(** [run options logic solvers ~models] checks that [solvers] do not contradict
    each other, and when [models] is set, that their models are correct. *)
val run :
  Cli.options -> Theory.t Crowbar.gen -> Solvers.t list -> models:bool -> int
