(* SPDX-License-Identifier: BSD-3-Clause
   Local closure of the integrated collecting transfer. MemoryPipelineInvariant
   instantiates concrete successful-prefix coverage under normalization.
   Progress, termination and timing certification remain separate obligations. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyValues AssemblyOrderValues AssemblyOrderInvariant
 MachineRoundCore CollectingSlots CollectingRound CollectingFinite CollectingReification
 CollectingNormalized CollectingBranchBoundary CfgCollecting AssemblyMemoryCFG MemoryPipelineCollecting.
Import ListNotations.
Definition memory_annotation := (memory_cfg_annotation * collecting_finite_core)%type.
Record memory_local_problem := MemoryLocalProblem {
 memory_local_program : memory_cfg_problem;
 memory_local_model : machine_round_model;
 memory_local_addresses : list Z;
 memory_local_exit : Z;
 memory_local_entry : memory_annotation
}.
Definition memory_annotation_included (a b:memory_annotation) :=
 memory_cfg_included (fst a) (fst b) && collecting_finite_core_leb (snd a) (snd b).
Definition memory_local_exit_missing p :=
 match memory_cfg_image (memory_local_program p) (memory_local_exit p) with None=>true | Some _=>false end.
Definition memory_local_terminal p (a:memory_annotation) :=
 Z.eqb (branch_value_pc (fst (fst a))) (memory_local_exit p) &&
 forallb (fun s=>match s with CollectingReusable _=>true | _=>false end)
 (collecting_slot_list (collecting_core_slots (collecting_finite_core_meaning (snd a)))) &&
 memory_local_exit_missing p.
Definition memory_local_successors p (a:memory_annotation) :=
 if memory_local_terminal p a then Some [] else
 match amemory_prepare (memory_local_program p) (memory_local_model p) (fst a)
   (collecting_finite_core_meaning (snd a)) with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess outputs=>Some (map (fun output=>Some (fst output,
   collecting_reify (memory_local_addresses p)
   (collecting_normalize_names (collecting_prepared_after (snd output))))) outputs) end.
Definition memory_local_interface p : invariant_interface unit memory_annotation :=
 {| initial_annotation:=fun _=>memory_local_entry p;
 annotation_admitted:=fun a=>memory_cfg_admitted (memory_local_program p) (fst a) && collecting_finite_core_admitb
   (round_core_model_capacity (memory_local_model p)) (snd a);
 annotation_included:=memory_annotation_included;
 derived_successors:=fun _=>memory_local_successors p |}.
Definition memory_local_check p := check_invariant (memory_local_interface p) tt.
Definition memory_local_check_work p := check_invariant_with_work (memory_local_interface p) tt.

(* Product interpretation before occurrence normalization. Coherence is a
   property of the represented concrete machine, not producer provenance. *)
Definition memory_annotation_gamma (a:memory_annotation)
 (s:memory_cfg_state * machine_round_core) :=
 memory_cfg_gamma (fst a) (fst s) /\
 collecting_core_gamma (collecting_finite_core_meaning (snd a)) (snd s) /\
 forall key, (key < 15)%nat ->
 AssemblyValueSemantics.loop_registers (AssemblyOrderSemantics.order_core (fst (fst s))) key =
 round_core_registers (snd s) key.
Theorem memory_annotation_included_contains a b s :
 memory_annotation_included a b = true -> memory_annotation_gamma a s -> memory_annotation_gamma b s.
Proof.
 unfold memory_annotation_included, memory_annotation_gamma.
 rewrite andb_true_iff. intros [Hv Hp] [Hg [Hc Hcoherence]].
 split; [eapply memory_cfg_included_sound; eauto|].
 split; [eapply collecting_finite_core_leb_contains; eauto|exact Hcoherence].
Qed.
