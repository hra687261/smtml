(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Solvers under test, and the oracles comparing their results. *)

open Smtml

type answer =
  [ `Sat of Model.t option
  | `Unsat
  | `Unknown
  ]

type t = private
  { kind : Solver_type.t
  ; check : Expr.t list -> answer
  }

(** [make ~timeout kind] is a solver of kind [kind], each [check] call of which
    is given [timeout] milliseconds. *)
val make : timeout:int -> Solver_type.t -> t

(** Fails the current test if a solver answered [sat] and another [unsat];
    [unknown] is compatible with every answer. *)
val check_answers : t list -> Typed.Bool.t -> unit

(** Like {!check_answers}, and also fails the current test if a model does not
    satisfy the formula, either by evaluation or, when the formula does not
    evaluate to a constant (quantifiers, partial models), because another solver
    proves the formula instantiated with the model to be unsatisfiable. *)
val check_models : t list -> Typed.Bool.t -> unit
