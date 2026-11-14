(* SPDX-License-Identifier: BSD-3-Clause
   Generic composition of a nonnegative count potential and a bounded rank
   for uncounted steps. No machine, time or invariant-production assumptions. *)
From Stdlib Require Import ZArith Lia.
From WcetProof Require Import PotentialCount.
Open Scope Z_scope.

Definition counted_progress_rank cap potential rank :=
  Z.to_nat ((cap+1)*potential+rank).
Theorem counted_progress_decreases cap before after rank_before rank_after charge :
  0 <= cap -> 0 <= before -> 0 <= after ->
  0 <= rank_before <= cap -> 0 <= rank_after <= cap ->
  (charge=0 \/ charge=1) -> after+charge <= before ->
  (charge=0 -> rank_after < rank_before) ->
  (counted_progress_rank cap after rank_after <
   counted_progress_rank cap before rank_before)%nat.
Proof.
  intros Hcap Hb Ha Hrb Hra Hcharge Hpay Hzero.
  unfold counted_progress_rank; apply Z2Nat.inj_lt; try nia.
Qed.

Theorem ranked_prefix_length {State} (step : State -> State -> Prop) increment
    invariant (rank : State -> nat) :
  count_invariant_closed step invariant ->
  (forall s t, invariant s -> step s t -> (rank t < rank s)%nat) ->
  forall s t count length, counted_path step increment s t count length ->
    invariant s -> (rank t + length <= rank s)%nat.
Proof.
  intros Hclosed Hdec s t count length Hpath; induction Hpath; intro Hi.
  - lia.
  - pose proof (counted_path_invariant _ _ _ Hclosed _ _ _ _ Hpath Hi) as Ht.
    specialize (IHHpath Hi); specialize (Hdec _ _ Ht H); lia.
Qed.
