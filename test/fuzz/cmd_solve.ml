(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

let run options logic solvers ~models =
  let check = if models then Solvers.check_models else Solvers.check_answers in
  Cli.run options ~name:"solve" (Gen.expr logic) (fun formula ->
    Logs.debug (fun m -> m "generated: %a" Smtml.Typed.Bool.pp formula);
    check solvers formula )
