(* SPDX-License-Identifier: BSD-3-Clause
   Finite program-image interpretation, independent of parsers and certificates. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import AssemblyOrderSemantics IntegerLookup.
Import ListNotations.
Open Scope Z_scope.
Definition order_code_image (code : list (Z*order_instruction)) : order_program :=
  let table := integer_table code in fun pc => integer_lookup table pc.
Lemma order_code_image_reference code pc :
 order_code_image code pc=integer_list_lookup code pc.
Proof. apply integer_table_lookup. Qed.
Lemma order_code_image_nil pc : order_code_image [] pc=None.
Proof. rewrite order_code_image_reference; reflexivity. Qed.
Lemma order_code_image_cons address ins rest pc :
 order_code_image ((address,ins)::rest) pc=
 if pc=?address then Some ins else order_code_image rest pc.
Proof. rewrite !order_code_image_reference; reflexivity. Qed.
Arguments order_code_image code pc : simpl never.
