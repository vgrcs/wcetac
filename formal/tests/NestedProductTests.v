(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import ZArith Lia.
From WcetProof Require Import NestedProduct PotentialCount.
Open Scope Z_scope.
Example symbolic_product_ignores_incoming n m incoming : 0<=n -> 1<=m ->
  exists t count length,
    counted_path nested_step nested_charge (NestedState n incoming m false) t count length /\
    nested_terminal t /\ count=n*m.
Proof. apply nested_product_terminates. Qed.
Example symbolic_product_zero_outer incoming : exists t count length,
    counted_path nested_step nested_charge (NestedState 0 incoming 5 false) t count length /\
    nested_terminal t /\ count=0.
Proof. apply (nested_product_terminates 0 5 incoming); lia. Qed.
Example symbolic_product_large incoming : exists t count length,
    counted_path nested_step nested_charge (NestedState 1000000 incoming 1000000 false) t count length /\
    nested_terminal t /\ count=1000000000000.
Proof. apply (nested_product_terminates 1000000 1000000 incoming); lia. Qed.
Example negative_outer_not_admitted : ~ nested_wf (NestedState (-1) 0 5 false).
Proof. unfold nested_wf; cbn; lia. Qed.
Example nonpositive_limit_not_admitted : ~ nested_wf (NestedState 3 0 0 false).
Proof. unfold nested_wf; cbn; lia. Qed.
