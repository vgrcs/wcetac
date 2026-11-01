(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission
  LRPipelineTiming LRFetchSemantics LRFetchSnapshots PipelineSnapshotAdmission
  PipelineScheduleTests.
Import ListNotations.
Open Scope nat_scope.

Definition snapshot_admission_access (cache address : nat) := cache + S address.
Definition snapshot_admission_join := Nat.max.
Definition snapshot_admission_warm_rounds :=
  [ {| lr_pipeline_issue_id := Some 0; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := Some 1; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := Some 2; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := None; lr_pipeline_retired_ids := [0] |};
    {| lr_pipeline_issue_id := Some 3; lr_pipeline_retired_ids := [1] |};
    {| lr_pipeline_issue_id := None; lr_pipeline_retired_ids := [2] |} ].
Definition snapshot_admission_miss_rounds :=
  [ {| lr_pipeline_issue_id := Some 0; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := Some 1; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := Some 2; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := None; lr_pipeline_retired_ids := [0] |};
    {| lr_pipeline_issue_id := Some 3; lr_pipeline_retired_ids := [1] |};
    {| lr_pipeline_issue_id := None; lr_pipeline_retired_ids := [] |};
    {| lr_pipeline_issue_id := None; lr_pipeline_retired_ids := [2] |} ].
Example snapshot_admission_warm_emitted :
  pipeline_emission pipeline_hit_timing 4 2 snapshot_admission_warm_rounds.
Proof.
  change (pipeline_emission pipeline_hit_timing 4 2 (pipeline_emit pipeline_hit_timing 4 2)).
  apply pipeline_emit_sound with (p:=pipeline_hit_program). exact pipeline_four_hits_operational.
Qed.
Example snapshot_admission_miss_emitted :
  pipeline_emission pipeline_miss_timing 4 2 snapshot_admission_miss_rounds.
Proof.
  change (pipeline_emission pipeline_miss_timing 4 2 (pipeline_emit pipeline_miss_timing 4 2)).
  apply pipeline_emit_sound with (p:=pipeline_miss_program). exact pipeline_four_with_miss_operational.
Qed.

(* Neither proof supplies a successful expansion. Valid local emission and
   the raw operational schedule suffice to construct all snapshot lookups. *)
Example snapshot_admission_warm_has_expansion :
  exists outputs last,
    lr_snapshot_expand Nat.eq_dec snapshot_admission_access snapshot_admission_join
      (lr_pipeline_round_word_list (fun i => i) snapshot_admission_warm_rounds)
      (lr_snapshot_empty 0) = Some (outputs,last) /\
    pipeline_snapshot_before pipeline_hit_timing 4 6 last.
Proof.
  exact (pipeline_emission_snapshots_exist (fun i=>i) snapshot_admission_access snapshot_admission_join
    pipeline_hit_program pipeline_hit_timing 4 2 snapshot_admission_warm_rounds 0
    pipeline_four_hits_operational snapshot_admission_warm_emitted).
Qed.
Example snapshot_admission_miss_has_expansion :
  exists outputs last,
    lr_snapshot_expand Nat.eq_dec snapshot_admission_access snapshot_admission_join
      (lr_pipeline_round_word_list (fun i => i) snapshot_admission_miss_rounds)
      (lr_snapshot_empty 0) = Some (outputs,last) /\
    pipeline_snapshot_before pipeline_miss_timing 4 7 last.
Proof.
  exact (pipeline_emission_snapshots_exist (fun i=>i) snapshot_admission_access snapshot_admission_join
    pipeline_miss_program pipeline_miss_timing 4 2 snapshot_admission_miss_rounds 0
    pipeline_four_with_miss_operational snapshot_admission_miss_emitted).
Qed.
Example snapshot_admission_young_pending_snapshot_survives :
  exists outputs last saved,
    lr_snapshot_expand Nat.eq_dec snapshot_admission_access snapshot_admission_join
      (lr_pipeline_round_word_list (fun i => i) snapshot_admission_warm_rounds)
      (lr_snapshot_empty 0) = Some (outputs,last) /\
    lr_snapshot_saved last 3 = Some saved /\ lr_snapshot_saved last 0 = None.
Proof.
  destruct snapshot_admission_warm_has_expansion as [outputs [last [Hex Hsupport]]].
  assert (Hyoung : exists saved, lr_snapshot_saved last 3 = Some saved).
  { apply (proj2 (Hsupport 3)). vm_compute; lia. }
  destruct Hyoung as [saved Hsaved]. exists outputs,last,saved. repeat split; try assumption.
  destruct (lr_snapshot_saved last 0) as [old|] eqn:Hold; [|reflexivity].
  assert (Hpresent : exists c,lr_snapshot_saved last 0=Some c) by (exists old; exact Hold).
  apply (proj1 (Hsupport 0)) in Hpresent. vm_compute in Hpresent. lia.
Qed.
Example snapshot_admission_stale_retirement_cannot_be_emitted :
  ~ pipeline_local_emission pipeline_hit_timing 4 4
    {| lr_pipeline_issue_id := Some 3; lr_pipeline_retired_ids := [0] |}.
Proof.
  intro H. pose proof (proj1 (pipeline_local_retire _ _ _ _ H 0) ltac:(simpl; auto)) as Hbad.
  vm_compute in Hbad. lia.
Qed.
Example snapshot_admission_duplicate_retirement_cannot_be_emitted :
  ~ pipeline_local_emission pipeline_hit_timing 4 3
    {| lr_pipeline_issue_id := None; lr_pipeline_retired_ids := [0;0] |}.
Proof.
  intro H. pose proof (pipeline_local_retire_unique _ _ _ _ H) as Hunique.
  simpl in Hunique. inversion Hunique; subst. apply H2. simpl; auto.
Qed.
Example snapshot_admission_reissue_cannot_be_emitted :
  ~ pipeline_local_emission pipeline_hit_timing 4 1
    {| lr_pipeline_issue_id := Some 0; lr_pipeline_retired_ids := [] |}.
Proof.
  intro H. pose proof (proj1 (pipeline_local_issue _ _ _ _ H 0) eq_refl) as Hbad.
  vm_compute in Hbad. lia.
Qed.
Print Assumptions snapshot_admission_warm_has_expansion.
Print Assumptions snapshot_admission_miss_has_expansion.
Print Assumptions snapshot_admission_young_pending_snapshot_survives.
