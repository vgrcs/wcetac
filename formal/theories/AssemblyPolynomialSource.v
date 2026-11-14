(* SPDX-License-Identifier: BSD-3-Clause
   Arbitrary-evidence termination theorem for the independently parsed source. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyParse NumericInputWire AssemblySourceMeaning AssemblySourceCorrespondence
  AssemblyOrderSemantics AssemblyOrderValues AssemblyValues AssemblyOrderSource AssemblyOrderSourceMeaning
  AssemblyOrderSourceLayout AssemblyOrderSourceCorrespondence AssemblyOrderSourceCount
  AssemblyOrderPotential AssemblyPolynomialTermination AssemblyPolynomialPotential AssemblyAffinePotential PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Definition polynomial_source_total_check text initial sites evidence :=
  (value_pc (order_value_core initial) =? 0) && match order_load_source text with
  | None => false
  | Some code => polynomial_total_evidence_check (order_code_image code) (order_source_exit code) initial sites evidence end.
Theorem polynomial_source_total_sound text initial sites evidence :
  polynomial_source_total_check text initial sites evidence=true ->
  exists statements, assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    (forall s, order_gamma initial s -> exists t count length,
      counted_path (order_source_step statements) (order_increment sites) s t count length /\
      order_pc t=source_end 0 statements /\ (~ exists u, order_source_step statements t u) /\
      0 <= count <= polynomial_total_upper evidence) /\
    (forall run, order_gamma initial (run 0%nat) ->
      ~ (forall n, order_source_step statements (run n) (run (S n)))) /\
    (forall s t count length, order_gamma initial s ->
      counted_path (order_source_step statements) (order_increment sites) s t count length ->
      (~ exists u, order_source_step statements t u) ->
      order_pc t=source_end 0 statements /\ 0 <= count <= polynomial_total_upper evidence).
Proof.
  unfold polynomial_source_total_check; rewrite andb_true_iff; intros [Hentry Hcheck].
  destruct (order_load_source text) as [code|] eqn:Hload; [|discriminate].
  destruct (order_source_load_sound _ _ Hload) as [statements [Hp [Hdoc [Hnd Hl]]]].
  assert (Hend : source_end 0 statements=order_source_exit code).
  { pose proof (order_source_layout_end _ _ _ _ Hl); unfold order_source_exit; lia. }
  exists statements; split; [exact Hp|]; split; [exact Hdoc|]; split.
  - intros s Hi.
    destruct (polynomial_total_terminates _ _ _ _ _ _ _ _ _ _ Hcheck Hi)
      as [t [count [length [Hpath [He [Hnone Hbound]]]]]].
    exists t,count,length; split.
    + apply (order_source_layout_paths _ _ _ _ _ _ _ Hnd Hl); exact Hpath.
    + split; [now rewrite Hend|]; split; [|exact Hbound].
      apply (order_source_layout_deadend _ _ _ Hnd Hl); exact Hnone.
  - split.
    + intros run Hi Hrun; eapply (polynomial_total_no_infinite _ _ _ _ _ _ _ _ _ _ Hcheck Hi).
      intro n; apply (order_source_layout_step _ _ _ _ Hnd Hl); apply Hrun.
    + intros s t count length Hi Hpath Hdead.
      apply (order_source_layout_paths _ _ _ _ _ _ _ Hnd Hl) in Hpath.
      apply (order_source_layout_deadend _ _ _ Hnd Hl) in Hdead.
      destruct (polynomial_total_maximal_finite _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi Hpath Hdead)
        as [He Hbound]. split; [now rewrite Hend|exact Hbound].
Qed.

(* Count checking does not require progress evidence. The shared container's
   rank fields are ignored by this independent entry point. *)
Definition polynomial_source_count_check text initial sites evidence :=
 (value_pc (order_value_core initial)=?0) && match order_load_source text with
 | None => false
 | Some code => polynomial_potential_check (order_code_image code) (order_source_exit code)
   initial (polynomial_total_rows evidence) sites (polynomial_total_forms evidence)
   (polynomial_total_upper evidence) end.
Theorem polynomial_source_count_sound text initial sites evidence :
 polynomial_source_count_check text initial sites evidence=true ->
 exists statements, assembly_parse_source text=NumericInputDecoded statements /\
 source_document_meaning text statements /\
 forall s t count length, order_gamma initial s ->
 counted_path (order_source_step statements) (order_increment sites) s t count length ->
 0<=count<=polynomial_total_upper evidence.
Proof.
 unfold polynomial_source_count_check; rewrite andb_true_iff; intros [Hentry Hcheck].
 destruct (order_load_source text) as [code|] eqn:Hload; [|discriminate].
 destruct (order_source_load_sound _ _ Hload) as [statements [Hp [Hdoc [Hnd Hl]]]].
 exists statements; split; [exact Hp|]; split; [exact Hdoc|].
 intros s t count length Hi Hpath.
 apply (order_source_layout_paths _ _ _ _ _ _ _ Hnd Hl) in Hpath.
 eapply polynomial_potential_prefix_bound; [exact Hcheck|exact Hi|exact Hpath].
Qed.
