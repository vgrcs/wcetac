(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Retiming can shorten the calculated residual drain while preserving the
   order of absolute completion times. Snapshot witnesses also check that a
   younger fetch remains in the global cache after its ownership is discarded. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineSchedule PipelineEmission LRPipelineTiming
  LRFetchSemantics LRFetchAlignment LRFetchSnapshots LRControlSnapshots LRControlWords.
Import ListNotations.
Open Scope nat_scope.

Definition cw_actual_program := PipelineProgram (fun i => Nat.eqb i 1) (fun _ => []).
Definition cw_calculated_program := PipelineProgram (fun i => i <=? 1) (fun _ => []).
Definition cw_actual_timing := PipelineTiming
  (fun i => nth i [0;1;2] 0) (fun i => nth i [1;3;4] 0) (fun i => nth i [3;5;6] 0).
Definition cw_calculated_timing := PipelineTiming
  (fun i => nth i [0;1;2] 0) (fun i => nth i [2;3;4] 0) (fun i => nth i [4;5;6] 0).
Definition cw_round issue retired := {|lr_pipeline_issue_id:=issue;lr_pipeline_retired_ids:=retired|}.
Definition cw_actual_prefix :=
  [cw_round (Some 0) [];cw_round (Some 1) [];cw_round (Some 2) [];cw_round None [0]].
Definition cw_calculated_prefix :=
  [cw_round (Some 0) [];cw_round (Some 1) [];cw_round (Some 2) [];cw_round None [];cw_round None [0]].
Definition cw_address (i:nat) := i.
Definition cw_access (cache:list nat) (a:nat) := a::cache.
Definition cw_join (a b:list nat) := a++b.
Definition cw_initial : @lr_snapshot_state nat (list nat) := lr_snapshot_empty [].
Definition cw_actual_result := lr_control_expand cw_access cw_join cw_address cw_actual_timing 1 cw_actual_prefix cw_initial.
Definition cw_calculated_result := lr_control_expand cw_access cw_join cw_address cw_calculated_timing 1 cw_calculated_prefix cw_initial.
Definition cw_events (result : option (list (@lr_fetch_event nat (list nat)) * @lr_snapshot_state nat (list nat))) : list (@lr_fetch_event nat (list nat)) :=
  match result with Some (events,_) => events | None => [] end.
Definition cw_last (result : option (list (@lr_fetch_event nat (list nat)) * @lr_snapshot_state nat (list nat))) := match result with Some (_,last) => last | None => cw_initial end.
Ltac cw_wait := first [apply pipeline_wait_ready; vm_compute; reflexivity
  |apply pipeline_wait_blocked;[vm_compute;reflexivity|cw_wait]].
Ltac cw_cases i := assert (i=0 \/ i=1 \/ i=2) as Hcases by lia;
  destruct Hcases as [Hcase|[Hcase|Hcase]]; subst i.
Example cw_actual_trace : pipeline_round_trace cw_actual_program cw_actual_timing 3.
Proof. constructor; intros i Hi; cw_cases i; try cw_wait; apply pipeline_tail_exists. Qed.
Example cw_calculated_trace : pipeline_round_trace cw_calculated_program cw_calculated_timing 3.
Proof. constructor; intros i Hi; cw_cases i; try cw_wait; apply pipeline_tail_exists. Qed.
Example cw_actual_emission : pipeline_emission cw_actual_timing 3 0 cw_actual_prefix.
Proof.
  change (pipeline_emission cw_actual_timing 3 0 (pipeline_emit cw_actual_timing 3 0)).
  eapply pipeline_emit_sound; exact cw_actual_trace.
Qed.
Example cw_calculated_emission : pipeline_emission cw_calculated_timing 3 0 cw_calculated_prefix.
Proof.
  change (pipeline_emission cw_calculated_timing 3 0 (pipeline_emit cw_calculated_timing 3 0)).
  eapply pipeline_emit_sound; exact cw_calculated_trace.
Qed.
Example cw_actual_coherent : lr_control_prefix_coherent cw_address cw_actual_timing 3 1 cw_actual_prefix.
Proof. split; [lia|]. eapply pipeline_emission_coherent; eauto using cw_actual_trace,cw_actual_emission. Qed.
Example cw_calculated_coherent : lr_control_prefix_coherent cw_address cw_calculated_timing 3 1 cw_calculated_prefix.
Proof. split; [lia|]. eapply pipeline_emission_coherent; eauto using cw_calculated_trace,cw_calculated_emission. Qed.
Example cw_residual_order_reverses :
  lr_control_suffix_rounds cw_actual_timing 1 = 2 /\
  lr_control_suffix_rounds cw_calculated_timing 1 = 1.
Proof. split; reflexivity. Qed.
Example cw_total_completion_unchanged :
  lr_fetch_round_count (cw_events cw_actual_result) = 6 /\
  lr_fetch_round_count (cw_events cw_calculated_result) = 6.
Proof. split; reflexivity. Qed.
Example cw_equal_resource_words :
  lr_fetch_resource_word (cw_events cw_actual_result) =
  lr_fetch_resource_word (cw_events cw_calculated_result).
Proof. reflexivity. Qed.
Example cw_computed_selected_snapshot :
  lr_fetch_resource_word (cw_events cw_actual_result) =
    [LRFetch 0;LRFetch 1;LRFetch 2;LRFetchRetire [0];LRFetchControl [1;0]].
Proof. reflexivity. Qed.
Example cw_younger_access_retained :
  lr_snapshot_cache (cw_last cw_actual_result) = [2;1;0;0;1;0].
Proof. reflexivity. Qed.
Example cw_selected_ownership_removed : lr_snapshot_saved (cw_last cw_actual_result) 1 = None.
Proof. reflexivity. Qed.
Example cw_younger_ownership_removed : lr_snapshot_saved (cw_last cw_actual_result) 2 = None.
Proof. reflexivity. Qed.
Example cw_final_table_empty : lr_snapshot_table_empty (cw_last cw_actual_result).
Proof. intros i. simpl. unfold lr_snapshot_write. destruct (Nat.eq_dec i 1); reflexivity. Qed.
Example cw_initial_control_word :
  lr_control_raw_word cw_address cw_actual_timing 0 [] =
    [LRSnapshotIssue 0 0;LRSnapshotIdle;LRSnapshotIdle;LRSnapshotIdle;LRSnapshotControl 0].
Proof. reflexivity. Qed.
Example cw_initial_control_exists :
  exists events final,
    lr_control_expand cw_access cw_join cw_address cw_actual_timing 0 [] cw_initial = Some (events,final) /\
    lr_snapshot_table_empty final.
Proof. apply lr_control_initial_expand_exists. Qed.
Example cw_emitted_control_exists :
  exists events final, cw_actual_result = Some (events,final) /\ lr_snapshot_table_empty final.
Proof.
  unfold cw_actual_result. eapply lr_control_emitted_expand_exists;
    eauto using cw_actual_trace,cw_actual_emission; lia.
Qed.
Example cw_missing_selected_fails :
  lr_control_expand cw_access cw_join cw_address cw_actual_timing 1 [] cw_initial = None.
Proof. reflexivity. Qed.
Example cw_reused_initial_identity_fails :
  lr_control_expand cw_access cw_join cw_address cw_actual_timing 0 []
    {|lr_snapshot_cache:=[];lr_snapshot_saved:=fun _=>Some []|} = None.
Proof. reflexivity. Qed.
Example cw_no_target_fetch :
  ~ In (LRFetch 9) (cw_events cw_actual_result).
Proof. simpl. intuition discriminate. Qed.
Example cw_common_word_theorem :
  lr_fetch_resource_word (cw_events cw_actual_result) = lr_fetch_resource_word (cw_events cw_calculated_result) /\
  cw_last cw_actual_result = cw_last cw_calculated_result.
Proof.
  eapply (lr_control_expanded_word cw_access cw_join cw_address
    cw_actual_program cw_actual_timing cw_calculated_program cw_calculated_timing 3 1
    cw_actual_prefix cw_calculated_prefix cw_initial).
  - exact cw_actual_trace.
  - exact cw_calculated_trace.
  - exact cw_actual_coherent.
  - exact cw_calculated_coherent.
  - reflexivity.
  - reflexivity.
Qed.
Example cw_count_theorem :
  lr_fetch_round_count (cw_events cw_actual_result) = S (pipeline_retire cw_actual_timing 1).
Proof.
  eapply (lr_control_expanded_rounds cw_access cw_join cw_address
    cw_actual_program cw_actual_timing 3 1 cw_actual_prefix cw_initial _ (cw_last cw_actual_result)).
  - exact cw_actual_trace.
  - exact cw_actual_coherent.
  - reflexivity.
Qed.
