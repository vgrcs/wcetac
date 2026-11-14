(* SPDX-License-Identifier: BSD-3-Clause
   Semantic domain adapters for the existing numeric three-slot collecting
   pipeline and local-memory timing profile. No LR or scheduling policy is
   introduced. Successful-step containment is reused without strengthening
   its scope to unsupported instruction forms. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import SemanticHull CollectingDomain CollectingSlots
 CollectingRound CollectingTimedRound MachineRoundCore LocalRoundTiming.
Import ListNotations.
Definition pipeline_universe (_ : machine_local_timed_state) := True.
Definition pipeline_domain := alternatives_domain pipeline_universe collecting_timed_gamma.
Definition pipeline_alpha S := alternatives_alpha pipeline_universe collecting_timed_gamma S.
Definition pipeline_embed rows := alternatives_embed pipeline_universe collecting_timed_gamma rows.
Definition pipeline_gamma (a : pipeline_domain) := semantic_gamma _ _ a.
Definition pipeline_le (a b : pipeline_domain) := semantic_le _ _ a b.
Theorem pipeline_adjunction S a :
 pipeline_le (pipeline_alpha S) a <-> forall c, S c -> pipeline_gamma a c.
Proof. apply alternatives_adjunction; intros; exact I. Qed.
Theorem pipeline_finite_gamma rows c :
 pipeline_gamma (pipeline_embed rows) c <-> exists a, In a rows /\ collecting_timed_gamma a c.
Proof. split; [intros [_ H]; exact H|intro H; split; [exact I|exact H]]. Qed.
Theorem pipeline_empty_bottom :
 semantic_equiv _ _ (pipeline_alpha (fun _=>False)) (pipeline_embed []).
Proof. apply alternatives_empty. Qed.
Theorem pipeline_union_exact rows other :
 semantic_equiv _ _ (pipeline_alpha (fun c=>
 pipeline_gamma (pipeline_embed rows) c \/ pipeline_gamma (pipeline_embed other) c))
 (pipeline_embed (rows++other)).
Proof. apply alternatives_union_exact. Qed.
Definition pipeline_post model delay a after := exists before label,
 collecting_timed_gamma a before /\ machine_local_timed_step model delay before label after.
Theorem pipeline_round_domain_sound model delay a outputs :
 collecting_timed_prepare model delay a=RoundCoreSuccess outputs ->
 pipeline_le (pipeline_alpha (pipeline_post model delay a))
   (pipeline_embed (map collecting_timed_after outputs)).
Proof.
 intro Hprepare; apply pipeline_adjunction; intros after [before [label [Hg Hstep]]].
 apply pipeline_finite_gamma.
 destruct (collecting_timed_prepare_contains Hg Hprepare Hstep) as [output [Hin [_ Hout]]].
 exists (collecting_timed_after output); split; [now apply in_map|exact Hout].
Qed.
(* This is a lifting of the existing component interpretation. In particular,
   clocks use <= while identities/phases remain exact, and cache snapshots
   retain cache_contains. It is not an abstraction of elapsed time alone. *)
Theorem pipeline_coverage_domain_sound rows upper :
 (forall a, In a rows -> exists b, In b upper /\
  forall c, collecting_timed_gamma a c -> collecting_timed_gamma b c) ->
 pipeline_le (pipeline_embed rows) (pipeline_embed upper).
Proof. apply alternatives_coverage_sound. Qed.
