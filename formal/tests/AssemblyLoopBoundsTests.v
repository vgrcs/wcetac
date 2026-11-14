(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Proof-object witnesses, including the exact independently parsed assembly.
   The small run evaluator is ONLY for regression traces, not the bound proof. *)
From Stdlib Require Import ZArith Lia List String.
From WcetProof Require Import PotentialCount AssemblyLoopBounds AssemblyLoopSource
  RegisterIdentity Word32.
Import ListNotations.
Open Scope Z_scope.

Definition loop_test_registers := register_write (fun _ => 0) R1 7.
Definition loop_test_initial := countdown_initial 3 loop_test_registers false.
Fixpoint loop_test_run fuel program state : loop_state :=
  match fuel with
  | O => state
  | S fuel' => match loop_next program state with
    | Some next => loop_test_run fuel' program next | None => state end end.

Example countdown_actual_backward_edge :
  loop_pc (loop_test_run 4 countdown_program loop_test_initial) = 0 /\
  countdown_value (loop_test_run 4 countdown_program loop_test_initial) = 2.
Proof. vm_compute; auto. Qed.
Example countdown_three_iterations :
  let last := loop_test_run 12 countdown_program loop_test_initial in
  loop_pc last=16 /\ countdown_value last=0 /\ register_read (loop_registers last) R1=10.
Proof. vm_compute; auto. Qed.

Example countdown_three_source_bound code t count length :
  loop_load_source countdown_source = Some code ->
  counted_path (loop_step (loop_code_image code)) countdown_increment
    loop_test_initial t count length -> 0<=count<=3.
Proof.
  intros Hload Hp; eapply countdown_source_prefix_bound with (upper:=3); eauto;
    unfold word_maximum; lia.
Qed.
Example countdown_large_bound_without_unfolding registers z t count length :
  counted_path (loop_step countdown_program) countdown_increment
    (countdown_initial 1000000 registers z) t count length -> 0<=count<=1000000.
Proof. intro Hp; eapply countdown_all_prefix_bound with (upper:=1000000); eauto;
  unfold word_maximum; lia. Qed.
Example countdown_nonleast_invariant registers z :
  countdown_invariant 100 (countdown_initial 3 registers z).
Proof. apply countdown_initial_invariant; lia. Qed.
Example countdown_backedge_count_is_two t count length :
  counted_path (loop_step countdown_program) countdown_back_increment
    loop_test_initial t count length -> countdown_terminal t -> count=2.
Proof.
  intros Hp Ht; replace 2 with (3-1) by lia.
  eapply countdown_completed_backedges with (upper:=3); eauto; unfold word_maximum; lia.
Qed.

Definition loop_test_before_sub := LoopState 4 (register_write loop_test_registers R0 3) false.
Definition loop_test_after_sub := LoopState 8 (register_write (loop_registers loop_test_before_sub) R0 2) false.
Example countdown_understated_potential_fails :
  ~ potential_local (loop_step countdown_program) countdown_increment
      (countdown_invariant 3) (fun _ => 0).
Proof.
  intro H.
  assert (Hi : countdown_invariant 3 loop_test_before_sub) by (right; left; split; [reflexivity|change (1<=3<=3); lia]).
  assert (Hs : loop_step countdown_program loop_test_before_sub loop_test_after_sub)
    by (vm_compute; reflexivity).
  destruct (H _ _ Hi Hs) as [_ Hbad]; change (1<=0) in Hbad; lia.
Qed.
Example countdown_too_small_invariant_fails :
  ~ countdown_invariant 2 loop_test_initial.
Proof. unfold countdown_invariant,loop_test_initial,countdown_initial,countdown_value;
  cbn; intuition lia. Qed.

(* Stale true Z would falsely exit at r0=1. This state does take that branch
   operationally, but is excluded by the independently proved CMP invariant. *)
Definition loop_stale_flags := LoopState 12 (register_write loop_test_registers R0 1) true.
Example countdown_stale_flags_not_admitted : ~ countdown_invariant 3 loop_stale_flags.
Proof. unfold countdown_invariant,loop_stale_flags,countdown_value; cbn; intuition discriminate. Qed.
Example countdown_stale_flags_really_exit :
  option_map loop_pc (loop_next countdown_program loop_stale_flags) = Some 16.
Proof. reflexivity. Qed.

Example decrement_can_wrap_without_invariant : word_wrap (word_minimum-1)=word_maximum.
Proof. vm_compute; reflexivity. Qed.
Example wrapped_decrement_does_not_pay : ~ (word_wrap (word_minimum-1)+1 <= word_minimum).
Proof. rewrite decrement_can_wrap_without_invariant; unfold word_minimum,word_maximum; lia. Qed.

Example undefined_target_rejected : loop_load_source "bne missing"%string = None.
Proof. vm_compute; reflexivity. Qed.
Example duplicate_label_rejected : loop_load_source "loop: loop: bne loop"%string = None.
Proof. vm_compute; reflexivity. Qed.
Example unsupported_compare_rejected : loop_load_source "cmp r0, r1"%string = None.
Proof. vm_compute; reflexivity. Qed.
Example unsupported_pc_write_rejected : loop_load_source "sub pc, pc, #1"%string = None.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions countdown_three_source_bound.
Print Assumptions countdown_large_bound_without_unfolding.
