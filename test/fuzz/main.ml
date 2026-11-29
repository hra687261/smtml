(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Cmdliner
open Cmdliner.Term.Syntax

let print_parse =
  let info =
    Cmd.info "parse-reparse"
      ~doc:"Check that printing then parsing a formula is the identity."
  in
  Cmd.v info
    (let+ options = Cli.options
     and+ logic = Cli.logic in
     Cmd_print_parse.run options logic )

let solve ~models name ~doc =
  Cmd.v (Cmd.info name ~doc)
    (let+ options = Cli.options
     and+ logic = Cli.logic
     and+ solvers = Cli.solvers in
     Cmd_solve.run options logic solvers ~models )

let cli =
  Cmd.group
    (Cmd.info "fuzz" ~doc:"Smt.ml fuzzer")
    [ print_parse
    ; solve ~models:false "sat"
        ~doc:"Check that no two solvers answer sat and unsat on a formula."
    ; solve ~models:true "model"
        ~doc:"Like $(b,sat), and also check the models of the solvers."
    ]

let () = exit (Cmd.eval' cli)
