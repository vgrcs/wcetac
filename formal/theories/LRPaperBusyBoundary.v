(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Literal discrete interval audit of Akesson/Hansson/Goossens DSD 2009,
   Definition 9 and equation (1). This is NOT a counterexample to a full LR
   scheduler contract. It shows that restricting the lower bound ONLY to
   arrival-defined busy intervals does not imply pending completion.
   w(lo-1,t-1)=w(t)-w(lo-1); provided service over [lo,t] is D(t+1)-D(lo).
   One ready unit request arrives at 1, is scheduled at 4, completes at 5.
   rho=1, theta=2. Its sole busy period is [1,1]; its recurrence deadline is 4.
   Time is integer (positive period starts); quantities remain exact Q. *)
From Stdlib Require Import ZArith QArith Qminmax Lqa Lia.
From WcetProof Require Import LRArithmetic LRCompletion LRService.
Local Open Scope Q_scope.

Definition paper_requested (t : Z) : Q := if Z.ltb t 1 then 0 else 1.
Definition paper_provided (t : Z) : Q := if Z.ltb t 5 then 0 else 1.
Definition paper_busy (lo hi : Z) : Prop :=
  (1 <= lo <= hi)%Z /\
  forall t, (lo <= t <= hi)%Z ->
    inject_Z (t-lo+1) <= paper_requested t - paper_requested (lo-1).
Definition paper_literal_service : Prop :=
  forall lo hi, paper_busy lo hi -> forall t, (lo <= t <= hi)%Z ->
    Qmax 0 (inject_Z (t-lo+1) - 2) <=
    paper_provided (t+1) - paper_provided lo.

Lemma paper_requested_after t : (1 <= t)%Z -> paper_requested t == 1.
Proof.
  intros H. unfold paper_requested. assert (E : Z.ltb t 1 = false) by (apply Z.ltb_ge; lia). rewrite E. reflexivity.
Qed.

Theorem paper_busy_unique lo hi : paper_busy lo hi -> lo = 1%Z /\ hi = 1%Z.
Proof.
  intros [[Hlo Hhi] Hbusy].
  assert (L : lo = 1%Z).
  { destruct (Z.eq_dec lo 1); [assumption|].
    specialize (Hbusy lo ltac:(lia)).
    rewrite paper_requested_after in Hbusy by lia.
    rewrite paper_requested_after in Hbusy by lia.
    replace (lo-lo+1)%Z with 1%Z in Hbusy by lia. exfalso. vm_compute in Hbusy. exact (Hbusy eq_refl). }
  subst lo. split; [reflexivity|].
  specialize (Hbusy hi ltac:(lia)).
  rewrite paper_requested_after in Hbusy by lia.
  change (inject_Z (hi-1+1) <= 1 - 0) in Hbusy.
  replace (hi-1+1)%Z with hi in Hbusy by lia.
  assert (Hq : inject_Z hi <= inject_Z 1) by (change (inject_Z hi <= 1); lra).
  rewrite <- Zle_Qle in Hq. lia.
Qed.

Theorem paper_singleton_busy : paper_busy 1 1.
Proof.
  split; [lia|]. intros t Ht. assert (t=1)%Z by lia. subst t. vm_compute; easy.
Qed.

(* Since every nonempty busy interval equals [1,1], that interval is maximal;
   checking all busy intervals below is stronger than checking maximal ones. *)
Theorem paper_delayed_service_satisfies_literal : paper_literal_service.
Proof.
  intros lo hi Hbusy t Ht.
  destruct (paper_busy_unique lo hi Hbusy) as [-> ->].
  assert (t=1)%Z by lia. subst t. vm_compute; easy.
Qed.

Theorem paper_service_monotone x y :
  (x <= y)%Z -> paper_provided x <= paper_provided y.
Proof.
  intros H. unfold paper_provided.
  destruct (Z.ltb x 5) eqn:Hx; destruct (Z.ltb y 5) eqn:Hy; try lra.
  apply Z.ltb_ge in Hx. apply Z.ltb_lt in Hy. lia.
Qed.

Theorem paper_service_one_unit_per_cycle t :
  paper_provided (t+1) - paper_provided t == 0 \/
  paper_provided (t+1) - paper_provided t == 1.
Proof.
  unfold paper_provided.
  destruct (Z.ltb (t+1) 5) eqn:Hnext; destruct (Z.ltb t 5) eqn:Hnow;
    try (left; ring); try (right; ring).
  apply Z.ltb_lt in Hnext. apply Z.ltb_ge in Hnow. lia.
Qed.

Theorem paper_first_completion :
  paper_provided 5 == 1 /\
  forall t, (t < 5)%Z -> paper_provided t == 0.
Proof.
  split; [reflexivity|]. intros t H. unfold paper_provided.
  assert (E : Z.ltb t 5 = true) by (apply Z.ltb_lt; exact H). rewrite E. reflexivity.
Qed.

Theorem paper_literal_does_not_force_recurrence :
  paper_literal_service /\
  ~ (inject_Z 5 <= lr_finish 2 1 1 0 1).
Proof.
  split; [exact paper_delayed_service_satisfies_literal|]. vm_compute; easy.
Qed.

Print Assumptions paper_busy_unique.
Print Assumptions paper_literal_does_not_force_recurrence.
