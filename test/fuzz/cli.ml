(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Cmdliner
open Cmdliner.Term.Syntax

type options =
  { seed : int64 option
  ; repeat : int
  ; randomness_file : string option
  ; infinity : bool
  }

let setup_log =
  let+ level = Logs_cli.level ~env:(Cmd.Env.info "VERBOSITY") ()
  and+ style_renderer = Fmt_cli.style_renderer () in
  Fmt_tty.setup_std_outputs ?style_renderer ();
  Logs.set_level level;
  Logs.set_reporter (Logs_fmt.reporter ())

let randomness_file =
  let doc =
    "A file containing some bytes, consulted in constructing test cases. When \
     $(b,afl-fuzz) is calling the test binary, use $(b,@@) to indicate that \
     $(b,afl-fuzz) should put its test case here (e.g. $(b,afl-fuzz -i input \
     -o output ./main.exe sat @@)). Re-run a test by supplying the test file \
     here (e.g. $(b,./main.exe sat output/crashes/id:000000)). If no file is \
     specified, the test will use OCaml's Random module as a source of \
     randomness for a predefined number of rounds."
  in
  Arg.(value & pos 0 (some file) None & info [] ~doc ~docv:"FILE")

let seed =
  let doc =
    "The seed for the PRNG. Use as an alternative to $(i,FILE) when running in \
     non-AFL (quickcheck) mode."
  in
  Arg.(value & opt (some int64) None & info [ "s"; "seed" ] ~doc ~docv:"SEED")

let repeat =
  let doc = "The number of tests to run in quickcheck mode." in
  Arg.(value & opt int 1 & info [ "r"; "repeat" ] ~doc ~docv:"N")

let infinity =
  let doc =
    "In non-AFL (quickcheck) mode, continue running until a test failure is \
     discovered."
  in
  Arg.(value & flag & info [ "i"; "infinite" ] ~doc)

let options =
  let+ () = setup_log
  and+ seed
  and+ repeat
  and+ randomness_file
  and+ infinity in
  { seed; repeat; randomness_file; infinity }

let logic =
  let doc = "Generate formulas in $(docv). By default, each test picks one." in
  let logics = List.map (fun l -> (Theory.to_string l, l)) Theory.all in
  let+ logic =
    Arg.(
      value
      & opt (some (enum logics)) None
      & info [ "logic" ] ~doc ~docv:"LOGIC" )
  in
  match logic with Some logic -> Crowbar.const logic | None -> Theory.gen

let solvers =
  let disabled =
    let doc = "Do not run $(docv). Can be repeated." in
    Arg.(
      value
      & opt_all Smtml.Solver_type.conv []
      & info [ "d"; "disable" ] ~doc ~docv:"SOLVER" )
  in
  let timeout =
    let doc = "Timeout of each solver call, in milliseconds." in
    Arg.(value & opt int 5000 & info [ "t"; "timeout" ] ~doc ~docv:"MS")
  in
  let+ disabled
  and+ timeout in
  Smtml.Solver_dispatcher.available
  |> List.filter (fun solver -> not (List.mem solver disabled))
  |> List.map (Solvers.make ~timeout)

let run { seed; repeat; randomness_file; infinity } ~name gen f =
  let test = Crowbar.make_test ~name [ gen ] f in
  Crowbar.run_test ~seed ~repeat ~randomness_file ~infinity ~test
