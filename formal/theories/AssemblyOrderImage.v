(* SPDX-License-Identifier: BSD-3-Clause
   Finite program-image interpretation, independent of parsers and certificates. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyOrderSemantics.
Import ListNotations.
Open Scope Z_scope.
Fixpoint order_code_image (code : list (Z*order_instruction)) : order_program :=
  fun pc => match code with [] => None | (address,ins)::rest =>
    if pc =? address then Some ins else order_code_image rest pc end.
