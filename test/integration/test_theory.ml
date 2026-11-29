(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

(** Checks that the solvers {!Theory.solvers} lists for a logic, among the
    installed ones, accept a formula using every feature of the logic. *)

open Smtml
open Typed

let c ty name = const ty name

let i = c Types.int "i"

let j = c Types.int "j"

let r = c Types.real "r"

let x = c Types.bitv32 "x"

let f = c Types.float32 "f"

let s = c Types.string "s"

let a = Arrays.symbol Types.(Arrays.ty bitv32 bitv32) "a"

let int n = Int.v (Z.of_int n)

let lia = Int.lt (Int.add i (Int.mul i (int 3))) (Int.div j (int 2))

let nia = Int.lt (Int.mul i j) (int 7)

let lra = Real.lt (Real.add r r) (Real.v 1.5)

let bv = Bitv32.lt (Bitv32.add x (Bitv32.rotate_left 3 x)) (Bitv32.clz x)

let array = Bitv32.eq (Arrays.select (Arrays.store a x x) x) x

let fp = Float32.lt (Float32.neg f) (Float32.add f f)

let bv_fp = Bitv32.lt (Bitv32.reinterpret_f32 f) x

let string = String.eq (String.concat [ s; s ]) (String.v "aa")

let string_int = Int.lt (String.length s) i

let quant =
  let v = var Types.int "v" in
  Bool.exists [ v ] (Int.eq v i)

let formula : type f. f Theory.t -> Bool.t list = function
  | QF_BOOL ->
    let b = c Types.bool "b" in
    [ Bool.and_ b (Bool.not (Bool.xor b b)) ]
  | QF_LIA -> [ lia ]
  | LIA -> [ lia; quant ]
  | QF_NIA -> [ lia; nia ]
  | QF_LRA -> [ lra ]
  | QF_BV -> [ bv ]
  | QF_ABV -> [ bv; array ]
  | QF_FP -> [ fp ]
  | QF_BVFP -> [ bv; fp; bv_fp ]
  | QF_SLIA -> [ lia; string; string_int ]
  | ALL ->
    [ lia
    ; nia
    ; lra
    ; Real.lt (Int.to_real i) r
    ; Int.lt (Real.to_int r) i
    ; bv
    ; Bitv32.lt (Bitv32.ext_rotate_left x x) x
    ; array
    ; Bool.eq a (Arrays.const Types.(Arrays.ty bitv32 bitv32) x)
    ; fp
    ; bv_fp
    ; string
    ; string_int
    ; String.lt s (String.v "b")
    ; quant
    ]

let check (Theory.Any logic) () =
  let formula = List.map Unsafe.unwrap (formula logic) in
  List.iter
    (fun solver ->
      let kind = Theory.solver_type solver in
      if Solver_dispatcher.is_available kind then
        let module Mappings = (val Solver_dispatcher.mappings_of_solver kind)
        in
        let module Solver = Solver.Batch (Mappings) in
        match Solver.check (Solver.create ()) formula with
        | `Sat | `Unsat | `Unknown -> ()
        | exception exn ->
          Alcotest.failf "%a failed on %a: %s" Solver_type.pp kind Theory.pp
            logic (Printexc.to_string exn) )
    (Theory.solvers logic)

let () =
  Alcotest.run "Theory"
    [ ( "solvers"
      , List.map
          (fun (Theory.Any logic as any) ->
            Alcotest.test_case (Fmt.str "%a" Theory.pp logic) `Quick (check any)
            )
          Theory.all )
    ]
