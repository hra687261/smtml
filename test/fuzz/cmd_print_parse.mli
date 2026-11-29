(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Checks that printing a formula and parsing it back gives the same formula.
*)

val run : Cli.options -> Theory.t Crowbar.gen -> int
