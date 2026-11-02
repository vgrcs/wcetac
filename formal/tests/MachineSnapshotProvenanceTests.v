(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   These witnesses distinguish snapshot shape, owner consistency and causal
   publication. In particular, entering Await does not publish a fetch. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity CacheLRU MachineRoundCore MachineBlocking
  LRPendingEvents MachineSnapshotProvenance MachineRoundCoreTests.
Import ListNotations.
Local Open Scope Z_scope.

Definition sp_probe (saved : machine_snapshot_table) serial address :=
  option_map (fun cache=>cache address) (saved serial).
Definition sp_prepare_saved model core saved := match machine_prepare_round model core with
  | RoundCoreSuccess prepared=>machine_snapshot_after prepared saved
  | RoundCoreUnknown _=>saved end.
Definition sp_first_saved := sp_prepare_saved round_test_model round_test_cold machine_snapshot_empty.
Definition sp_second_saved := sp_prepare_saved round_test_two_model round_test_first_miss sp_first_saved.

Example sp_initial_has_no_ghost_owners :
  machine_snapshot_owned round_test_cold machine_snapshot_empty.
Proof. apply machine_snapshot_initial. Qed.

Example sp_pending_begin_publishes_no_snapshot :
  machine_begin_round round_test_model round_test_cold=RoundCoreSuccess (MachineAwait round_test_cold) /\
  machine_snapshot_public_update round_test_model None (MachineBoundary round_test_cold) machine_snapshot_empty 0%nat=None.
Proof. split; reflexivity. Qed.

Example sp_resume_publishes_own_post_access_snapshot :
  (exists after, machine_resume_round round_test_model round_test_cold (LRDepartureEvent 0 3)=Some after) /\
  sp_probe (machine_snapshot_public_update round_test_model (Some (LRDepartureEvent 0 3))
    (MachineAwait round_test_cold) machine_snapshot_empty) 0%nat 0=Some (Some (0%nat,0)).
Proof. split; [eexists; reflexivity|reflexivity]. Qed.

Example sp_two_fetches_keep_distinct_causal_snapshots :
  sp_probe sp_second_saved 0%nat 0=Some (Some (0%nat,0)) /\
  sp_probe sp_second_saved 0%nat 4=Some None /\
  sp_probe sp_second_saved 1%nat 0=Some (Some (1%nat,0)) /\
  sp_probe sp_second_saved 1%nat 4=Some (Some (0%nat,4)).
Proof. repeat split; reflexivity. Qed.

Definition sp_two_old_saved : machine_snapshot_table :=
  fun serial=>if Nat.leb serial 1 then Some (fun _=>None) else None.

Example sp_stalled_decode_keeps_its_owner :
  sp_probe (sp_prepare_saved round_test_two_model round_test_hazard_core sp_two_old_saved) 1%nat 0=Some None /\
  sp_prepare_saved round_test_two_model round_test_hazard_core sp_two_old_saved 0%nat=None.
Proof. split; reflexivity. Qed.

Definition sp_one_old_saved : machine_snapshot_table :=
  fun serial=>if Nat.eqb serial 0 then Some (fun _=>None) else None.

Example sp_issue_and_retire_update_different_entries :
  sp_prepare_saved round_test_two_model round_test_issue_retire_core sp_one_old_saved 0%nat=None /\
  sp_probe (sp_prepare_saved round_test_two_model round_test_issue_retire_core sp_one_old_saved) 1%nat 4=
    Some (Some (0%nat,4)).
Proof. split; reflexivity. Qed.

Definition sp_repeated_address := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 7 0 round_test_zero []))
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 8 0.
Definition sp_seven_saved : machine_snapshot_table :=
  fun serial=>if Nat.eqb serial 7 then Some (fun _=>None) else None.

Example sp_same_address_does_not_overwrite_previous_occurrence :
  sp_probe (sp_prepare_saved round_test_model sp_repeated_address sp_seven_saved) 7%nat 0=Some None /\
  sp_probe (sp_prepare_saved round_test_model sp_repeated_address sp_seven_saved) 8%nat 0=Some (Some (0%nat,0)).
Proof. split; reflexivity. Qed.

Definition sp_stale_task := round_test_task RoundDI 0 0 round_test_zero [].
Definition sp_stale_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive sp_stale_task) (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.

Example sp_old_admission_does_not_establish_causal_snapshot :
  machine_round_core_admitted round_test_model sp_stale_core=true /\
  ~machine_snapshot_owned sp_stale_core sp_first_saved.
Proof.
  split; [reflexivity|]. intros [Hlookup _].
  specialize (Hlookup sp_stale_task ltac:(now left)).
  apply (f_equal (fun entry=>option_map (fun cache=>cache 0) entry)) in Hlookup.
  vm_compute in Hlookup; discriminate.
Qed.

Example sp_consistency_does_not_require_reachable_annotations :
  machine_snapshot_owned sp_repeated_address sp_seven_saved.
Proof.
  split.
  - intros task [Heq|[Hbad|[Hbad|[]]]]; try discriminate. inversion Heq; subst; reflexivity.
  - intros serial cache Hsaved. unfold sp_seven_saved in Hsaved.
    destruct (Nat.eqb serial 7) eqn:Hserial; [|discriminate]. apply Nat.eqb_eq in Hserial.
    exists (round_test_task RoundDI 7 0 round_test_zero []). split; [now left|].
    unfold MachineRoundOrdering.machine_round_task_serial; simpl; symmetry; exact Hserial.
Qed.

Example sp_all_actual_paths_have_derived_ghost_provenance model registers entry inputs after :
  MachineRankedRuns.machine_ranked_path (fun state input next=>
    machine_transition model input state=RoundCoreSuccess (Some next))
    (MachineBoundary (machine_round_initial model registers entry)) inputs after ->
  exists final,
    machine_snapshot_execution model (MachineBoundary (machine_round_initial model registers entry))
      machine_snapshot_empty inputs after final /\
    machine_snapshot_owned (machine_snapshot_blocking_core after) final.
Proof. apply machine_actual_initial_path_has_snapshot_provenance. Qed.
