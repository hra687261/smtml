(* SPDX-License-Identifier: MIT *)
(* Copyright (C) 2023-2026 formalsec *)
(* Written by the Smtml programmers *)

type t =
  | QF_BOOL
  | QF_LIA
  | LIA
  | QF_NIA
  | QF_LRA
  | QF_BV
  | QF_ABV
  | QF_FP
  | QF_BVFP
  | QF_SLIA
  | ALL

type arith =
  | No
  | Linear
  | Nonlinear

type features =
  { int : arith
  ; real : arith
  ; bv : bool
  ; fp : bool
  ; arrays : bool
  ; strings : bool
  ; quantifiers : bool
  }

let all =
  [ QF_BOOL
  ; QF_LIA
  ; LIA
  ; QF_NIA
  ; QF_LRA
  ; QF_BV
  ; QF_ABV
  ; QF_FP
  ; QF_BVFP
  ; QF_SLIA
  ; ALL
  ]

let none =
  { int = No
  ; real = No
  ; bv = false
  ; fp = false
  ; arrays = false
  ; strings = false
  ; quantifiers = false
  }

let features = function
  | QF_BOOL -> none
  | QF_LIA -> { none with int = Linear }
  | LIA -> { none with int = Linear; quantifiers = true }
  | QF_NIA -> { none with int = Nonlinear }
  | QF_LRA -> { none with real = Linear }
  | QF_BV -> { none with bv = true }
  | QF_ABV -> { none with bv = true; arrays = true }
  | QF_FP -> { none with fp = true }
  | QF_BVFP -> { none with bv = true; fp = true }
  | QF_SLIA -> { none with int = Linear; strings = true }
  | ALL ->
    { int = Nonlinear
    ; real = Nonlinear
    ; bv = true
    ; fp = true
    ; arrays = true
    ; strings = true
    ; quantifiers = true
    }

let to_string = function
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
  | ALL -> "ALL"

let pp fmt logic = Fmt.string fmt (to_string logic)

let gen = Crowbar.choose (List.map Crowbar.const all)
