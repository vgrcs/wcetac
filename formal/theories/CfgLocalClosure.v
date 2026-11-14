(* SPDX-License-Identifier: BSD-3-Clause
   Local closure of the integrated collecting transfer. CfgCheckedInvariant
   instantiates concrete successful-prefix coverage under normalization.
   Progress, termination and timing certification remain separate obligations. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyValues AssemblyOrderValues AssemblyOrderInvariant
 MachineRoundCore CollectingSlots CollectingRound CollectingFinite CollectingReification
 CollectingNormalized CollectingBranchBoundary CfgCollecting.
Import ListNotations.
Definition cfg_annotation := (order_value * collecting_finite_core)%type.
Record cfg_local_problem := CfgLocalProblem {
 cfg_local_program : AssemblyOrderSemantics.order_program;
 cfg_local_model : machine_round_model;
 cfg_local_addresses : list Z;
 cfg_local_exit : Z;
 cfg_local_entry : cfg_annotation
}.
Definition cfg_annotation_included (a b:cfg_annotation) :=
 order_included (fst a) (fst b) && collecting_finite_core_leb (snd a) (snd b).
Definition cfg_local_exit_missing p :=
 match cfg_local_program p (cfg_local_exit p) with None=>true | Some _=>false end.
Definition cfg_local_terminal p (a:cfg_annotation) :=
 Z.eqb (branch_value_pc (fst a)) (cfg_local_exit p) &&
 forallb (fun s=>match s with CollectingReusable _=>true | _=>false end)
 (collecting_slot_list (collecting_core_slots (collecting_finite_core_meaning (snd a)))) &&
 cfg_local_exit_missing p.
Definition cfg_local_successors p (a:cfg_annotation) :=
 if cfg_local_terminal p a then Some [] else
 match acfg_prepare (cfg_local_program p) (cfg_local_model p) (fst a)
   (collecting_finite_core_meaning (snd a)) with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess outputs=>Some (map (fun output=>Some (fst output,
   collecting_reify (cfg_local_addresses p)
   (collecting_normalize_names (collecting_prepared_after (snd output))))) outputs) end.
Definition cfg_local_interface p : invariant_interface unit cfg_annotation :=
 {| initial_annotation:=fun _=>cfg_local_entry p;
 annotation_admitted:=fun a=>collecting_finite_core_admitb
   (round_core_model_capacity (cfg_local_model p)) (snd a);
 annotation_included:=cfg_annotation_included;
 derived_successors:=fun _=>cfg_local_successors p |}.
Definition cfg_local_check p := check_invariant (cfg_local_interface p) tt.
Definition cfg_local_check_work p := check_invariant_with_work (cfg_local_interface p) tt.

(* Product interpretation before occurrence normalization. Coherence is a
   property of the represented concrete machine, not producer provenance. *)
Definition cfg_annotation_gamma (a:cfg_annotation)
 (s:AssemblyOrderSemantics.order_state * machine_round_core) :=
 order_gamma (fst a) (fst s) /\
 collecting_core_gamma (collecting_finite_core_meaning (snd a)) (snd s) /\
 forall key, (key < 15)%nat ->
 AssemblyValueSemantics.loop_registers (AssemblyOrderSemantics.order_core (fst s)) key =
 round_core_registers (snd s) key.
Theorem cfg_annotation_included_contains a b s :
 cfg_annotation_included a b = true -> cfg_annotation_gamma a s -> cfg_annotation_gamma b s.
Proof.
 unfold cfg_annotation_included, cfg_annotation_gamma.
 rewrite andb_true_iff. intros [Hv Hp] [Hg [Hc Hcoherence]].
 split; [eapply order_included_sound; eauto|].
 split; [eapply collecting_finite_core_leb_contains; eauto|exact Hcoherence].
Qed.
