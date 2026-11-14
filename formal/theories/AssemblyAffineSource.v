(* SPDX-License-Identifier: BSD-3-Clause
   Source-facing count and total-correctness boundaries. Source parsing and
   loading are performed inside checking; supplied evidence cannot replace them.
   Entry is the first instruction (address zero), not a special label name. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import AssemblyParse NumericInputWire AssemblyValueSemantics
  AssemblyValueSource AssemblySourceMeaning AssemblySourceLayout AssemblySourceCorrespondence
  AssemblyValues AssemblyValueAnalysis AssemblyValueThresholds PotentialCount AssemblyPotential
  AssemblyPotentialInference AssemblyProgress AssemblyProgressInference AssemblyAffineForm AssemblyAffinePotential
  AssemblyAffineProgress AssemblyAffineInference.
Import ListNotations.
Open Scope Z_scope.

Definition affine_source_exit (code : list (Z * loop_instruction)) := 4*Z.of_nat (List.length code).
Definition affine_source_count_check text initial rows sites witness :=
  (value_pc initial =? 0) && match loop_load_source text with
  | None => false
  | Some code => affine_witness_check (loop_code_image code) (affine_source_exit code) initial rows sites witness
  end.
Definition affine_source_total_check text initial sites evidence :=
  (value_pc initial =? 0) && match loop_load_source text with
  | None => false
  | Some code => affine_total_evidence_check (loop_code_image code) (affine_source_exit code) initial sites evidence
  end.
Definition affine_source_total_analyze value_fuel candidate_fuel potential_fuel progress_fuel text initial sites :=
  if value_pc initial =? 0 then match loop_load_source text with
  | None => None
  | Some code => affine_total_analyze_thresholds value_fuel (value_program_thresholds code) candidate_fuel potential_fuel progress_fuel
      (loop_code_image code) (affine_source_exit code) initial sites
  end else None.

Theorem affine_source_total_analyze_checked vf budget pf rf text initial sites evidence :
  affine_source_total_analyze vf budget pf rf text initial sites=Some evidence ->
  affine_source_total_check text initial sites evidence=true.
Proof.
  unfold affine_source_total_analyze,affine_source_total_check.
  destruct (value_pc initial =? 0); [|discriminate].
  destruct (loop_load_source text) as [code|]; [|discriminate].
  cbn; apply affine_total_analyze_thresholds_checked.
Qed.

Theorem affine_source_count_sound text initial rows sites witness :
  affine_source_count_check text initial rows sites witness=true ->
  exists statements, assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    forall s t count length, value_gamma initial s ->
      counted_path (source_step statements) (potential_increment sites) s t count length ->
      0 <= count <= affine_witness_upper witness.
Proof.
  unfold affine_source_count_check; rewrite andb_true_iff; intros [Hentry Hcheck].
  destruct (loop_load_source text) as [code|] eqn:Hload; [|discriminate].
  destruct (source_load_sound _ _ Hload) as [statements [Hp [Hdoc [Hnd Hl]]]].
  exists statements; split; [exact Hp|]; split; [exact Hdoc|].
  intros s t count length Hi Hpath; apply (source_layout_paths _ _ _ _ _ _ _ Hnd Hl) in Hpath.
  eapply affine_check_prefix_bound; [exact Hcheck|exact Hi|exact Hpath].
Qed.

Theorem affine_source_total_sound text initial sites evidence :
  affine_source_total_check text initial sites evidence=true ->
  exists statements, assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    (forall s, value_gamma initial s -> exists t count length,
      counted_path (source_step statements) (potential_increment sites) s t count length /\
      loop_pc t=source_end 0 statements /\ (~ exists u, source_step statements t u) /\
      0 <= count <= affine_witness_upper (affine_total_witness evidence)) /\
    (forall run, value_gamma initial (run 0%nat) ->
      ~ (forall n, source_step statements (run n) (run (S n)))) /\
    (forall s t count length, value_gamma initial s ->
      counted_path (source_step statements) (potential_increment sites) s t count length ->
      (~ exists u, source_step statements t u) ->
      loop_pc t=source_end 0 statements /\ 0 <= count <= affine_witness_upper (affine_total_witness evidence)).
Proof.
  unfold affine_source_total_check; rewrite andb_true_iff; intros [Hentry Hcheck].
  destruct (loop_load_source text) as [code|] eqn:Hload; [|discriminate].
  destruct (source_load_sound _ _ Hload) as [statements [Hp [Hdoc [Hnd Hl]]]].
  assert (Hend : source_end 0 statements=affine_source_exit code).
  { pose proof (source_layout_end _ _ _ _ Hl); unfold affine_source_exit; lia. }
  exists statements; split; [exact Hp|]; split; [exact Hdoc|]; split.
  - intros s Hi.
    destruct (affine_total_terminates _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi)
      as [t [count [length [Hpath [He [Hnone Hbound]]]]]].
    exists t,count,length; split.
    + apply (source_layout_paths _ _ _ _ _ _ _ Hnd Hl); exact Hpath.
    + split; [now rewrite Hend|]; split; [|exact Hbound].
      apply (source_layout_deadend _ _ _ Hnd Hl); exact Hnone.
  - split.
    + intros run Hi Hrun; eapply (affine_total_no_infinite _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi).
      intro n; apply (source_layout_step _ _ _ _ Hnd Hl); apply Hrun.
    + intros s t count length Hi Hpath Hdead.
      apply (source_layout_paths _ _ _ _ _ _ _ Hnd Hl) in Hpath.
      apply (source_layout_deadend _ _ _ Hnd Hl) in Hdead.
      destruct (affine_total_maximal_finite _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi Hpath Hdead)
        as [He Hbound]. split; [now rewrite Hend|exact Hbound].
Qed.
