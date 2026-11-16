(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgLRBound.
Local Open Scope Q_scope.
Example fractional_lr_parameters_accepted :
 lr_parameters_validb (1#2) (1#3) (3#2)=true.
Proof. reflexivity. Qed.
Example zero_rate_rejected theta amount :
 lr_parameters_validb theta 0 amount=false.
Proof. unfold lr_parameters_validb; destruct (Qle_bool 0 theta); reflexivity. Qed.
Example negative_latency_rejected :
 lr_parameters_validb (-1) 1 1=false.
Proof. reflexivity. Qed.
Example negative_request_size_rejected :
 lr_parameters_validb 0 1 (-1)=false.
Proof. reflexivity. Qed.
Example cfg_zero_rate_rejects_arbitrary_evidence p evidence g witness project dimensions
 initial rows sites terms offsets upper ranks cap theta :
 cfg_lr_bound_components_check p evidence theta 0 g witness project dimensions
 initial rows sites terms offsets upper ranks cap=false.
Proof. unfold cfg_lr_bound_components_check; rewrite zero_rate_rejected; reflexivity. Qed.
Example memory_zero_rate_rejects_arbitrary_evidence p evidence g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap theta :
 memory_lr_bound_components_check p evidence theta 0 g witness project dimensions
 valueEvidence sites terms offsets upper ranks cap=false.
Proof. unfold memory_lr_bound_components_check; rewrite zero_rate_rejected; reflexivity. Qed.
