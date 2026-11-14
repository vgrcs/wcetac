(* SPDX-License-Identifier: BSD-3-Clause
   Source-facing prefix count checking. No inference or fixed-point search. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import AssemblyParse NumericInputWire AssemblySourceCorrespondence
  AssemblyOrderSource AssemblyOrderSourceMeaning AssemblyOrderSourceCorrespondence
  AssemblyOrderSemantics AssemblyValues AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderPotential
  AssemblyAffinePotential PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Record order_count_evidence := OrderCountEvidence {
  order_count_rows : list order_value;
  order_count_witness : affine_witness
}.
Definition order_source_exit (code : list (Z*order_instruction)) := 4*Z.of_nat (List.length code).
Definition order_source_count_check text initial sites evidence :=
  (value_pc (order_value_core initial) =? 0) && match order_load_source text with
  | None => false
  | Some code => order_witness_check (order_code_image code) (order_source_exit code) initial
      (order_count_rows evidence) sites (order_count_witness evidence) end.
Theorem order_source_count_sound text initial sites evidence :
  order_source_count_check text initial sites evidence=true ->
  exists statements, assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    forall s t count length, order_gamma initial s ->
      counted_path (order_source_step statements) (order_increment sites) s t count length ->
      0<=count<=affine_witness_upper (order_count_witness evidence).
Proof.
  unfold order_source_count_check; rewrite andb_true_iff; intros [Hentry Hcheck].
  destruct (order_load_source text) as [code|] eqn:Hload; [|discriminate].
  destruct (order_source_load_sound _ _ Hload) as [statements [Hp [Hdoc [Hnd Hl]]]].
  exists statements; split; [exact Hp|]; split; [exact Hdoc|].
  intros s t count length Hi Hpath.
  apply (order_source_layout_paths _ _ _ _ _ _ _ Hnd Hl) in Hpath.
  eapply order_potential_prefix_bound; [exact Hcheck|exact Hi|exact Hpath].
Qed.
