(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import MachineRankedRuns.
Import ListNotations.

Definition countdown_step (before : nat) (_ : unit) (after : nat) :=
  before = S after.

Lemma countdown_preserves before event after :
  True -> countdown_step before event after -> True.
Proof. auto. Qed.

Lemma countdown_decreases before event after :
  True -> countdown_step before event after -> after < before.
Proof. unfold countdown_step; intros _ ->; lia. Qed.

Lemma countdown_progress state :
  True -> state = 0 \/ exists event after, countdown_step state event after.
Proof.
  intros _. destruct state; [left; reflexivity|right; exists tt, state; reflexivity].
Qed.

Example countdown_arbitrary_initial_state_terminates state :
  exists events after, machine_ranked_path countdown_step state events after /\
    after = 0 /\ length events <= state.
Proof.
  apply (machine_ranked_terminal_path_exists countdown_step (fun _ => True)
    (fun state => state = 0) (fun state => state)
    countdown_preserves countdown_decreases countdown_progress state I).
Qed.

Example countdown_maximal_endpoint_is_explicit_zero state events after :
  machine_ranked_path countdown_step state events after ->
  machine_ranked_maximal countdown_step after -> after = 0.
Proof.
  intros Hpath Hmaximal.
  eapply (machine_ranked_maximal_is_terminal countdown_step (fun _ => True)
    (fun state => state = 0) countdown_preserves countdown_progress); eauto.
Qed.

Example countdown_nonterminal_empty_path_is_not_maximal :
  machine_ranked_path countdown_step 5 [] 5 /\
  ~ machine_ranked_maximal countdown_step 5.
Proof.
  split; [constructor|]. intros Hmaximal. exact (Hmaximal tt 4 eq_refl).
Qed.

Example countdown_no_infinite_run states events :
  ~ (forall index, countdown_step (states index) (events index) (states (S index))).
Proof.
  apply (machine_ranked_no_infinite_run countdown_step (fun _ => True)
    (fun state => state) countdown_preserves countdown_decreases states events I).
Qed.

(* Decrease alone does not establish successful completion: an empty
   transition relation can be stuck away from the declared terminal. *)
Example decreasing_but_stuck_requires_progress :
  (forall (before : nat) (event : unit) (after : nat), False -> after < before) /\
  machine_ranked_maximal (fun (_ : nat) (_ : unit) (_ : nat) => False) 1 /\
  1 <> 0.
Proof. split; [intros; contradiction|]. split; [intros event after H; exact H|lia]. Qed.
