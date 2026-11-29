(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

open Smtml

type answer =
  [ `Sat of Model.t option
  | `Unsat
  | `Unknown
  ]

type t =
  { kind : Solver_type.t
  ; check : Expr.t list -> answer
  }

(* [with_timeout ~timeout f] runs [f] in a child process, killed after
   [timeout] milliseconds. Backends do not reliably honour their own timeout
   parameter (Alt-Ergo and Bitwuzla ignore it), and a crash of the solver is
   reported instead of killing the fuzzer. *)
let with_timeout ~timeout f =
  let input, output = Unix.pipe ~cloexec:true () in
  match Unix.fork () with
  | 0 ->
    Unix.close input;
    let result = try Ok (f ()) with exn -> Error (Printexc.to_string exn) in
    let output = Unix.out_channel_of_descr output in
    Marshal.to_channel output result [];
    close_out output;
    Unix._exit 0
  | pid ->
    Unix.close output;
    let input = Unix.in_channel_of_descr input in
    let result =
      match
        Unix.select
          [ Unix.descr_of_in_channel input ]
          [] []
          (Float.of_int timeout /. 1000.)
      with
      | [], _, _ ->
        Unix.kill pid Sys.sigkill;
        None
      | _ -> (
        match (Marshal.from_channel input : (_, string) result) with
        | result -> Some result
        | exception End_of_file -> Some (Error "the solver crashed") )
    in
    close_in input;
    ignore (Unix.waitpid [] pid);
    result

let make ~timeout kind =
  let module Mappings = (val Solver_dispatcher.mappings_of_solver kind) in
  let module Mappings = Mappings.Fresh.Make () in
  let module Solver = Solver.Batch (Mappings) in
  let check exprs =
    let solve () =
      (* A fresh solver per query, as not every backend implements [reset]. *)
      let solver = Solver.create () in
      match Solver.check solver exprs with
      | `Sat -> `Sat (Solver.model solver)
      | (`Unsat | `Unknown) as answer -> answer
    in
    match with_timeout ~timeout solve with
    | None -> `Unknown
    | Some (Ok answer) -> answer
    | Some (Error msg) -> Crowbar.failf "%a: %s" Solver_type.pp kind msg
  in
  { kind; check }

let pp_answer fmt = function
  | `Sat _ -> Fmt.string fmt "sat"
  | `Unsat -> Fmt.string fmt "unsat"
  | `Unknown -> Fmt.string fmt "unknown"

let pp_answers =
  Fmt.(list ~sep:comma (pair ~sep:(any ": ") Solver_type.pp pp_answer))

let solve solvers formula =
  let formula = Typed.Unsafe.unwrap formula in
  List.map
    (fun solver ->
      let answer = solver.check [ formula ] in
      Logs.debug (fun m ->
        m "%a answered %a" Solver_type.pp solver.kind pp_answer answer );
      (solver.kind, answer) )
    solvers

let compare_answers answers =
  let is_sat = function _, `Sat _ -> true | _ -> false in
  let is_unsat = function _, `Unsat -> true | _ -> false in
  if List.exists is_sat answers && List.exists is_unsat answers then
    Crowbar.failf "solvers disagree: %a" pp_answers answers

let check_answers solvers formula = compare_answers (solve solvers formula)

(* [Some e] when evaluating [formula] under [model] gives [e], [None] when the
   evaluator does not support some constant operation (e.g. [fp.isNormal]) or
   raises on it (e.g. bitvector division by zero). *)
let instantiate model formula =
  let values = Model.get_bindings model |> List.to_seq |> Symbol.Map.of_seq in
  match Expr.inline_symbol_values values formula |> Expr.simplify with
  | instance -> Some instance
  | exception (Failure _ | Division_by_zero | Eval.Eval_error _) -> None

(* The model as equalities between its symbols and their values. The generic
   equality is the SMT-LIB [=], so floats are compared structurally. *)
let equalities model =
  List.map
    (fun (symbol, value) ->
      Expr.relop Ty_bool Eq (Expr.symbol symbol) (Expr.value value) )
    (Model.get_bindings model)

let pp_model = Model.pp ~no_values:false

let check_model solvers formula (kind, model) =
  let formula = Typed.Unsafe.unwrap formula in
  let refute assertions =
    (* Including the solver that produced the model, which should not
       contradict itself. *)
    List.iter
      (fun solver ->
        match solver.check assertions with
        | `Unsat ->
          Crowbar.failf
            "%a proved that the model of %a does not satisfy the formula:@ %a"
            Solver_type.pp solver.kind Solver_type.pp kind pp_model model
        | `Sat _ | `Unknown -> () )
      solvers
  in
  match instantiate model formula with
  | Some instance -> (
    match Expr.view instance with
    | Val True -> ()
    | Val False ->
      Crowbar.failf "the model of %a does not satisfy the formula:@ %a"
        Solver_type.pp kind pp_model model
    | _ -> refute [ instance ] )
  | None -> refute (formula :: equalities model)

let check_models solvers formula =
  let answers = solve solvers formula in
  (* Models are checked first: when solvers disagree, a correct model shows
     which one is wrong. *)
  List.iter
    (function
      | kind, `Sat (Some model) -> check_model solvers formula (kind, model)
      | _, (`Sat None | `Unsat | `Unknown) -> () )
    answers;
  compare_answers answers
