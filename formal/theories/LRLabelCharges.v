(* SPDX-License-Identifier: BSD-3-Clause
   Reuse label-based graph arithmetic for normalized LR charges. The derived
   delay is a calculated service increment, not an actual response bound. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import LRArithmetic LRSemantics LRResidualTiming LocalRoundTiming CfgLRTiming.
Import ListNotations.
Local Open Scope Q_scope.
Definition lr_label_delay theta rho amount := theta+amount/rho.
Theorem lr_label_charge_exact theta rho amount label :
 0<=theta ->
 lr_residual_charge theta rho 0 (cfg_lr_label_event amount label) ==
 local_round_charge (lr_label_delay theta rho amount) label.
Proof.
 intro Ht; destruct label; simpl; try reflexivity.
 unfold lr_residual_charge; simpl.
 rewrite lr_finish_diagonal by exact Ht.
 unfold lr_label_delay. setoid_replace (0+theta+amount/rho) with (theta+amount/rho) by ring. reflexivity.
Qed.
Theorem lr_label_charge_sum_exact theta rho amount labels :
 0<=theta ->
 lr_zero_charges theta rho (map (cfg_lr_label_event amount) labels) ==
 local_round_charge_sum (lr_label_delay theta rho amount) labels.
Proof.
 intro Ht; induction labels; simpl; [reflexivity|].
 rewrite lr_label_charge_exact by exact Ht. rewrite IHlabels; reflexivity.
Qed.
