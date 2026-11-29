(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

let run options logic =
  Cli.run options ~name:"print parse" (Gen.expr logic) (fun formula ->
    let formula = Typed.Unsafe.unwrap formula in
    let printed = Fmt.str "%a" Expr.Printer.pp_expr formula in
    match Parse.Smtml.Expr.from_string printed with
    | Error (`Msg msg) -> Crowbar.failf "cannot parse %s: %s" printed msg
    | Ok parsed ->
      if not (Expr.equal formula parsed) then
        Crowbar.failf "%s was parsed as %a" printed Expr.pp parsed )
