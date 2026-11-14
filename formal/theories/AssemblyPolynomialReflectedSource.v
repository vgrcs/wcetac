(* SPDX-License-Identifier: BSD-3-Clause
   Pure source consumer: identities and successor obligations computed internally. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValues AssemblyOrderValues AssemblyOrderProgress AssemblyOrderSource AssemblyOrderSourceCount
 AssemblyPolynomialTermination AssemblyPolynomialReflected AssemblyPolynomialRelationalSource
 AssemblyPolynomialRelationalTermination.
Open Scope Z_scope.
Definition reflected_source_count_check text initial sites evidence witnesses :=
 (value_pc (order_value_core initial)=?0) && match order_load_source text with
 | None => false
 | Some code => reflected_potential_check (order_code_image code) (order_source_exit code) initial
   (polynomial_total_rows evidence) sites (polynomial_total_forms evidence) witnesses
   (polynomial_total_upper evidence) end.
Definition reflected_source_total_check text initial sites evidence witnesses :=
 (value_pc (order_value_core initial)=?0) && match order_load_source text with
 | None => false
 | Some code => reflected_potential_check (order_code_image code) (order_source_exit code) initial
   (polynomial_total_rows evidence) sites (polynomial_total_forms evidence) witnesses
   (polynomial_total_upper evidence) && order_progress_check (order_code_image code) (order_source_exit code)
   (polynomial_total_rows evidence) sites (polynomial_total_ranks evidence) (polynomial_total_cap evidence) end.
Theorem reflected_source_count_certificate text initial sites evidence witnesses :
 reflected_source_count_check text initial sites evidence witnesses=true ->
 relational_source_count_certificate text initial sites evidence.
Proof.
 unfold reflected_source_count_check,relational_source_count_certificate.
 rewrite andb_true_iff; intros [Hpc Hc]; apply Z.eqb_eq in Hpc; split; [exact Hpc|].
 destruct (order_load_source text); [eapply reflected_potential_sound; exact Hc|discriminate].
Qed.
Theorem reflected_source_total_certificate text initial sites evidence witnesses :
 reflected_source_total_check text initial sites evidence witnesses=true ->
 relational_source_total_certificate text initial sites evidence.
Proof.
 unfold reflected_source_total_check,relational_source_total_certificate.
 rewrite andb_true_iff; intros [Hpc Hc]; apply Z.eqb_eq in Hpc; split; [exact Hpc|].
 destruct (order_load_source text); [|discriminate].
 apply andb_true_iff in Hc as [Hc Hp]; split; [eapply reflected_potential_sound; exact Hc|exact Hp].
Qed.
(* Compose the existing full source theorems without additional premises. *)
Definition reflected_source_count_sound text initial sites evidence witnesses
 (H : reflected_source_count_check text initial sites evidence witnesses=true) :=
 relational_source_count_sound text initial sites evidence
  (reflected_source_count_certificate _ _ _ _ _ H).
Definition reflected_source_symbolic_count_sound text initial sites evidence witnesses
 (H : reflected_source_count_check text initial sites evidence witnesses=true) :=
 relational_source_symbolic_count_sound text initial sites evidence
  (reflected_source_count_certificate _ _ _ _ _ H).
Definition reflected_source_total_sound text initial sites evidence witnesses
 (H : reflected_source_total_check text initial sites evidence witnesses=true) :=
 relational_source_total_sound text initial sites evidence
  (reflected_source_total_certificate _ _ _ _ _ H).
