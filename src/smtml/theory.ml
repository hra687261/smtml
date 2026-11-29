(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

type feature =
  [ `Bool
  | `Lia
  | `Nia
  | `Lra
  | `Nra
  | `Real_to_int
  | `Bv
  | `Bv_ext
  | `Fp
  | `Array
  | `Const_array
  | `String
  | `String_order
  | `Quant
  ]

type _ t =
  | QF_BOOL : [ `Bool ] t
  | QF_LIA : [ `Bool | `Lia ] t
  | LIA : [ `Bool | `Lia | `Quant ] t
  | QF_NIA : [ `Bool | `Lia | `Nia ] t
  | QF_LRA : [ `Bool | `Lra ] t
  | QF_BV : [ `Bool | `Bv ] t
  | QF_ABV : [ `Bool | `Bv | `Array ] t
  | QF_FP : [ `Bool | `Fp ] t
  | QF_BVFP : [ `Bool | `Bv | `Fp ] t
  | QF_SLIA : [ `Bool | `Lia | `String ] t
  | ALL : feature t

type any = Any : _ t -> any

let all =
  [ Any QF_BOOL
  ; Any QF_LIA
  ; Any LIA
  ; Any QF_NIA
  ; Any QF_LRA
  ; Any QF_BV
  ; Any QF_ABV
  ; Any QF_FP
  ; Any QF_BVFP
  ; Any QF_SLIA
  ; Any ALL
  ]

let pp : type f. f t Fmt.t =
 fun fmt logic ->
  Fmt.string fmt
    ( match logic with
    | QF_BOOL -> "QF_BOOL"
    | QF_LIA -> "QF_LIA"
    | LIA -> "LIA"
    | QF_NIA -> "QF_NIA"
    | QF_LRA -> "QF_LRA"
    | QF_BV -> "QF_BV"
    | QF_ABV -> "QF_ABV"
    | QF_FP -> "QF_FP"
    | QF_BVFP -> "QF_BVFP"
    | QF_SLIA -> "QF_SLIA"
    | ALL -> "ALL" )

(* A datatype rather than an abbreviation, so that ['f] is not erased. *)
type 'f solver = Solver of Solver_type.t [@@unboxed]

let solver_type (Solver kind) = kind

(* z3, Bitwuzla, Alt-Ergo and SMTZilla were checked by running them on each
   feature; cvc5 and Colibri2 come from their mappings and integration tests. *)
let z3 : [< feature ] solver = Solver Z3_solver

let bitwuzla :
  [< `Bool | `Bv | `Bv_ext | `Fp | `Array | `Const_array | `Quant ] solver =
  Solver Bitwuzla_solver

let alt_ergo : [< `Bool | `Lia | `Nia | `Lra | `Nra | `Bv | `Quant ] solver =
  Solver Altergo_solver

let cvc5 :
  [< `Bool
  | `Lia
  | `Nia
  | `Lra
  | `Nra
  | `Real_to_int
  | `Bv
  | `Fp
  | `Array
  | `String
  | `Quant
  ]
  solver =
  Solver Cvc5_solver

let colibri2 : [< `Bool | `Lia | `Lra | `Bv | `Fp | `Array | `Quant ] solver =
  Solver Colibri2_solver

let smtzilla :
  [< `Bool | `Bv | `Bv_ext | `Fp | `Array | `Const_array | `Quant ] solver =
  Solver Smtzilla_solver

(* Listing a solver that lacks one of the features of a logic is a type
   error. *)
let solvers : type f. f t -> f solver list = function
  | QF_BOOL -> [ z3; bitwuzla; alt_ergo; cvc5; colibri2; smtzilla ]
  | QF_LIA -> [ z3; alt_ergo; cvc5; colibri2 ]
  | LIA -> [ z3; alt_ergo; cvc5; colibri2 ]
  | QF_NIA -> [ z3; alt_ergo; cvc5 ]
  | QF_LRA -> [ z3; alt_ergo; cvc5; colibri2 ]
  | QF_BV -> [ z3; bitwuzla; alt_ergo; cvc5; colibri2; smtzilla ]
  | QF_ABV -> [ z3; bitwuzla; cvc5; colibri2; smtzilla ]
  | QF_FP -> [ z3; bitwuzla; cvc5; colibri2; smtzilla ]
  | QF_BVFP -> [ z3; bitwuzla; cvc5; colibri2; smtzilla ]
  | QF_SLIA -> [ z3; cvc5 ]
  | ALL -> [ z3 ]
