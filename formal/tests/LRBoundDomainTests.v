(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRBoundDomain.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_half_context : lr_bound_context :=
  {| lr_bound_theta := 1#2; lr_bound_rate := 2;
     lr_bound_arrival := 3; lr_bound_previous := 5;
     lr_bound_size := 1 |}.

Example bound_context_uses_previous_envelope :
  lr_context_finish lr_half_context == 11#2.
Proof. vm_compute. reflexivity. Qed.
Example principal_encoding_respects_rational_equality :
  lr_lower_equiv (lr_principal (2#4)) (lr_principal (1#2)).
Proof. apply lr_principal_equiv. reflexivity. Qed.
Example finite_bound_family_embeds_exactly :
  lr_lower_equiv (lr_finite_principal_join [1#2; 3#2; 1#3])
                 (lr_principal (3#2)).
Proof. exact (lr_finite_principal_max [1#2; 3#2; 1#3]). Qed.
Example empty_bound_family_is_bottom :
  lr_lower_equiv (lr_finite_principal_join []) lr_lower_bottom.
Proof. apply lr_finite_principal_max. Qed.
Example exact_context_bound_is_in_gamma :
  lr_context_gamma (lr_principal (11#2)) lr_half_context.
Proof. apply lr_context_gamma_principal. rewrite bound_context_uses_previous_envelope.
  apply Qle_refl. Qed.
Example underestimated_context_bound_not_in_gamma :
  ~ lr_context_gamma (lr_principal 5) lr_half_context.
Proof. rewrite lr_context_gamma_principal, bound_context_uses_previous_envelope. lra. Qed.
Example no_rational_max_for_open_bound_family :
  forall b, ~ lr_lower_equiv
    (lr_lower_join (fun a => exists q, q < 1 /\ a = lr_principal q))
    (lr_principal b).
Proof.
  intros b H. apply (lr_strict_lower_not_principal 1 b).
  intros q. rewrite <- (lr_strict_lower_union 1 q). apply H.
Qed.
Example nonleast_calculated_context_bound_is_allowed :
  lr_lower_le (lr_context_alpha (fun c => c = lr_half_context)) (lr_principal 6).
Proof.
  apply lr_context_alpha_principal. intros c ->.
  rewrite bound_context_uses_previous_envelope. lra.
Qed.

(* These are supplied-bound statements: no request context or calculation
   function is an argument to beta, alpha or gamma. *)
Example supplied_bound_beta_has_no_context_argument :
  lr_lower_equiv (lr_bound_beta (11#2)) (lr_principal (11#2)).
Proof. apply lr_lower_equiv_refl. Qed.

Example exact_supplied_bound_is_in_gamma :
  lr_bound_gamma (lr_principal (11#2)) (11#2).
Proof. apply lr_bound_gamma_principal, Qle_refl. Qed.

Example underestimated_supplied_bound_not_in_gamma :
  ~ lr_bound_gamma (lr_principal 5) (11#2).
Proof. rewrite lr_bound_gamma_principal. lra. Qed.

Example supplied_bound_beta_respects_fraction_encodings :
  lr_lower_equiv (lr_bound_beta (22#4)) (lr_bound_beta (11#2)).
Proof. apply lr_bound_beta_equiv. reflexivity. Qed.

Example singleton_supplied_bound_embeds_exactly :
  lr_lower_equiv (lr_bound_alpha (fun q => q == (11#2))) (lr_bound_beta (11#2)).
Proof. apply lr_bound_alpha_singleton. Qed.

Example finite_supplied_bound_alpha_uses_rational_max :
  lr_lower_equiv (lr_bound_alpha (fun q => In q [1#2; 3#2; 1#3]))
    (lr_principal (3#2)).
Proof. exact (lr_bound_finite_alpha [1#2; 3#2; 1#3]). Qed.

Example finite_supplied_bound_empty_alpha_is_bottom :
  lr_lower_equiv (lr_bound_alpha (fun q => In q [])) lr_lower_bottom.
Proof. exact (lr_bound_finite_alpha []). Qed.

Example larger_supplied_bound_representation_is_allowed :
  lr_lower_le (lr_bound_alpha (fun q => q == (11#2))) (lr_principal 6).
Proof. apply lr_bound_alpha_principal. intros q Hq. rewrite Hq. lra. Qed.

Example context_beta_calculates_then_represents :
  lr_lower_equiv (lr_context_beta lr_half_context) (lr_bound_beta (11#2)).
Proof.
  rewrite lr_context_beta_factor. apply lr_bound_beta_equiv.
  exact bound_context_uses_previous_envelope.
Qed.

Example context_alpha_is_supplied_bound_image_alpha :
  lr_lower_equiv (lr_context_alpha (fun c => c = lr_half_context))
    (lr_bound_alpha (lr_context_finish_image (fun c => c = lr_half_context))).
Proof. apply lr_context_alpha_factor. Qed.

Example context_gamma_factors_through_calculated_bound :
  lr_context_gamma (lr_principal 6) lr_half_context <->
  lr_bound_gamma (lr_principal 6) (lr_context_finish lr_half_context).
Proof. apply lr_context_gamma_factor. Qed.

Example finite_context_alpha_still_calculates_the_bounds :
  lr_lower_equiv (lr_context_alpha (fun c => In c [lr_half_context]))
    (lr_principal (11#2)).
Proof.
  eapply lr_lower_equiv_trans; [apply lr_context_finite_alpha|].
  simpl. apply lr_principal_equiv. exact bound_context_uses_previous_envelope.
Qed.

Print Assumptions lr_bound_adjunction.
Print Assumptions lr_bound_alpha_best.
Print Assumptions lr_bound_alpha_singleton.
Print Assumptions lr_bound_finite_alpha.
Print Assumptions lr_context_adjunction.
Print Assumptions lr_context_alpha_best.
Print Assumptions lr_context_beta_factor.
Print Assumptions lr_context_alpha_factor.
Print Assumptions lr_context_gamma_factor.
Print Assumptions lr_context_finite_alpha.
Print Assumptions lr_strict_lower_not_principal.
