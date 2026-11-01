(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Operational warm-cache versus must-unknown fixture.  Labels originate in
   local incoming caches, and the scheduling program is built from labels. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import PipelineSchedule LRSemantics LRFetchSemantics
  LRFetchAlignment LRPipelineTiming CacheLRU LRPipelineTimingTests LRFetchClassification.
Import ListNotations.

Definition classification_actual_labels : list (@lr_classified_event unit (@age_cache unit unit)) :=
  [LRClassifiedFetch 0 tt false;LRClassifiedFetch 1 tt false;LRClassifiedFetch 2 tt false;
   LRClassifiedIdle;LRClassifiedRetire lp_saved].
Definition classification_must_labels : list (@lr_classified_event unit (@age_cache unit unit)) :=
  [LRClassifiedFetch 0 tt true;LRClassifiedFetch 1 tt false;LRClassifiedFetch 2 tt false;
   LRClassifiedIdle;LRClassifiedIdle;LRClassifiedRetire lp_saved].

Ltac classification_actual_step event :=
  lazymatch goal with
  | |- lr_classified_actual_run ?hit ?access ?theta ?rho ?size ?next _ ?before ?after =>
    eapply (lr_classified_actual_cons hit access theta rho size next event before _ _ after)
  end.
Ltac classification_must_step event :=
  lazymatch goal with
  | |- lr_classified_must_run ?hit ?access ?join ?charge ?next _ ?before ?after =>
    apply (lr_classified_must_cons hit access join charge next event before _ after)
  end.

Example classification_actual_from_local_steps :
  lr_classified_actual_run cache_hit lp_actual_access 1 1 1 0
    classification_actual_labels lp_before lp_after.
Proof.
  unfold classification_actual_labels.
  classification_actual_step (@LRFetch unit (@age_cache unit unit) tt); [apply lr_fetch_hit_step; reflexivity|].
  classification_actual_step (@LRFetch unit (@age_cache unit unit) tt); [apply lr_fetch_hit_step; reflexivity|].
  classification_actual_step (@LRFetch unit (@age_cache unit unit) tt); [apply lr_fetch_hit_step; reflexivity|].
  classification_actual_step (@LRFetchIdle unit (@age_cache unit unit)); [apply lr_fetch_idle_step|].
  classification_actual_step (@LRFetchRetire unit (@age_cache unit unit) lp_saved); [apply lr_fetch_retire_step|]. constructor.
Qed.
Example classification_must_from_local_steps :
  lr_classified_must_run cache_hit lp_access lp_join 2 0 classification_must_labels lp_shadow
    (lr_fetch_shadow_run cache_hit lp_access lp_join 2 lp_calculated_events lp_shadow).
Proof.
  unfold classification_must_labels.
  classification_must_step (@LRFetch unit (@age_cache unit unit) tt).
  classification_must_step (@LRFetch unit (@age_cache unit unit) tt).
  classification_must_step (@LRFetch unit (@age_cache unit unit) tt).
  classification_must_step (@LRFetchIdle unit (@age_cache unit unit)).
  classification_must_step (@LRFetchIdle unit (@age_cache unit unit)).
  classification_must_step (@LRFetchRetire unit (@age_cache unit unit) lp_saved). constructor.
Qed.
Example classification_actual_erases_to_operational_run :
  lr_fetch_run cache_hit lp_actual_access 1 1 1 lp_actual_events lp_before lp_after.
Proof.
  exact (lr_classified_actual_erasure cache_hit lp_actual_access 1 1 1 0
    classification_actual_labels lp_before lp_after classification_actual_from_local_steps).
Qed.
Example classification_ids_are_occurrences_not_addresses :
  lr_classified_ids classification_actual_labels = [0;1;2] /\
  lr_classified_ids classification_must_labels = [0;1;2].
Proof. split; reflexivity. Qed.
Example classification_actual_ids_derived :
  lr_classified_ids classification_actual_labels =
    seq 0 (length (lr_classified_misses classification_actual_labels)).
Proof.
  exact (lr_classified_actual_ids cache_hit lp_actual_access 1 1 1 0
    classification_actual_labels lp_before lp_after classification_actual_from_local_steps).
Qed.
Example classification_programs_can_differ :
  pipeline_fetch_extra (lr_classified_program (fun _ => []) classification_actual_labels) 0 = false /\
  pipeline_fetch_extra (lr_classified_program (fun _ => []) classification_must_labels) 0 = true.
Proof. split; reflexivity. Qed.
Example classification_actual_program_checked :
  lr_pipeline_classification (lr_classified_program (fun _ => []) classification_actual_labels) 2
    (lr_fetch_actual_hits cache_hit lp_actual_access lp_warm lp_actual_events).
Proof.
  exact (lr_classified_actual_program cache_hit lp_actual_access 1 1 1
    classification_actual_labels lp_before lp_after (fun _ => []) 2
    classification_actual_from_local_steps ltac:(cbn; lia)).
Qed.
Example classification_must_program_checked :
  lr_pipeline_classification (lr_classified_program (fun _ => []) classification_must_labels) 2
    (lr_fetch_must_hits cache_hit lp_access lp_join lp_must lp_calculated_events).
Proof.
  exact (lr_classified_must_program cache_hit lp_access lp_join 2
    classification_must_labels lp_shadow
    (lr_fetch_shadow_run cache_hit lp_access lp_join 2 lp_calculated_events lp_shadow)
    (fun _ => []) 2 classification_must_from_local_steps ltac:(cbn; lia)).
Qed.
Example classification_nonzero_prefix_id_allocation :
  exists labels,
    lr_classified_actual_run cache_hit lp_actual_access 1 1 1 7 labels lp_before lp_after /\
    lr_classified_erase_list labels = lp_actual_events.
Proof.
  apply lr_classified_actual_exists. exact lp_operational_actual_run.
Qed.
Example classification_calculation_always_labels_existing_fold :
  exists labels,
    lr_classified_must_run cache_hit lp_access lp_join 2 0 labels lp_shadow
      (lr_fetch_shadow_run cache_hit lp_access lp_join 2 lp_calculated_events lp_shadow) /\
    lr_classified_erase_list labels = lp_calculated_events.
Proof. apply lr_classified_must_exists. Qed.

(* A boundary that forgets residency changes the next locally computed bit.
   No bit equality is supplied for the changed cache. *)
Definition classification_forget_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt;LRFetchControl cache_empty;LRFetch tt;LRFetchIdle].
Definition classification_forget_labels : list (@lr_classified_event unit (@age_cache unit unit)) :=
  [LRClassifiedFetch 0 tt true;LRClassifiedControl cache_empty;LRClassifiedFetch 1 tt true;LRClassifiedIdle].
Example classification_control_join_changes_next_local_bit :
  lr_classified_must_run cache_hit lp_access lp_join 2 0 classification_forget_labels lp_shadow
    (lr_fetch_shadow_run cache_hit lp_access lp_join 2 classification_forget_events lp_shadow).
Proof.
  unfold classification_forget_labels.
  classification_must_step (@LRFetch unit (@age_cache unit unit) tt).
  classification_must_step (@LRFetchControl unit (@age_cache unit unit) cache_empty).
  classification_must_step (@LRFetch unit (@age_cache unit unit) tt).
  classification_must_step (@LRFetchIdle unit (@age_cache unit unit)). constructor.
Qed.
Example classification_empty_run :
  lr_classified_actual_run cache_hit lp_actual_access 1 1 1 0
    ([] : list (@lr_classified_event unit (@age_cache unit unit))) lp_before lp_before /\
  pipeline_fetch_extra (lr_classified_program (fun _ => [])
    ([] : list (@lr_classified_event unit (@age_cache unit unit)))) 0 = false.
Proof. split; [constructor|reflexivity]. Qed.

Print Assumptions classification_actual_program_checked.
Print Assumptions classification_must_program_checked.
Print Assumptions classification_nonzero_prefix_id_allocation.
Print Assumptions classification_control_join_changes_next_local_bit.
Example classification_cannot_forge_concrete_miss after :
  ~ lr_classified_actual_run cache_hit lp_actual_access 1 1 1 0
    [@LRClassifiedFetch unit (@age_cache unit unit) 0 tt true] lp_before after.
Proof.
  intros Hrun. inversion Hrun; subst.
  destruct event; discriminate.
Qed.
Example classification_cannot_forge_occurrence_id after :
  ~ lr_classified_actual_run cache_hit lp_actual_access 1 1 1 0
    [@LRClassifiedFetch unit (@age_cache unit unit) 7 tt false] lp_before after.
Proof.
  intros Hrun. inversion Hrun; subst.
  destruct event; discriminate.
Qed.
