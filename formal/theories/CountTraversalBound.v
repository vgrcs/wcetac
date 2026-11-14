(* SPDX-License-Identifier: BSD-3-Clause
   Flow capacities may come from an independently proved execution-length
   bound rather than graph counter annotations. No machine dependency. *)
From Stdlib Require Import List ZArith QArith Lia.
From WcetProof Require Import Count Flow CountFlow.
Open Scope Z_scope.
Lemma count_increment_unit edge dimension : 0 <= count_increment edge dimension <= 1.
Proof. unfold count_increment; destruct (count_dimension edge); [destruct (Nat.eqb n dimension)|]; lia. Qed.
Theorem count_prefix_length_bound graph node counts steps :
 count_prefix graph node counts steps -> forall dimension,
 0 <= counts dimension <= Z.of_nat steps.
Proof.
 intro H; induction H; intro dimension; [cbn; lia|].
 specialize (IHcount_prefix dimension); pose proof (count_increment_unit e dimension).
 rewrite Nat2Z.inj_succ; lia.
Qed.
Theorem count_flow_length_bound cg fg fw projection node counts steps upper :
 check_count_flow cg fg projection=true -> check_flow fg fw=true ->
 count_prefix cg node counts steps ->
 count_flow_project projection node=flow_exit fg ->
 Z.of_nat steps<=upper ->
 (forall i, (i<flow_size fg)%nat -> upper<=flow_capacity (flow_edge_at fg i)) ->
 (count_flow_charge fg counts <= flow_claimed fw)%Q.
Proof.
 intros Hprojection Hflow Hprefix Hexit Hsteps Hcaps.
 destruct (checked_count_prefix_projects _ _ _ Hprojection _ _ _ Hprefix)
  as [fc [charge [Hp [Hcounts Hcharge]]]].
 rewrite Hexit in Hp; rewrite <- Hcharge.
 eapply checked_flow_bounds_completed_path; [exact Hflow|exact Hp|].
 intros i Hi; rewrite Hcounts, <- Zle_Qle.
 pose proof (count_prefix_length_bound _ _ _ _ Hprefix i); specialize (Hcaps i Hi); lia.
Qed.
