(* SPDX-License-Identifier: BSD-3-Clause
   Bounds for the count component's retained invariant and row-scan metrics.
   These budgets are specifications, never extra consumer executions. *)
From Stdlib Require Import List Arith Bool Lia.
From WcetProof Require Import CfgComponentResult OrderCountWork PotentialLookup
 InvariantDetailedWork InvariantArray Invariant InvariantResult CountArray
 TableConstructionWork AssemblyOrderIndexed AssemblyOrderValues.
Local Open Scope nat_scope.
Definition order_count_rows_budget program site terms rows :=
 2+2*List.length rows+
 fold_right(fun a total=>order_potential_row_budget program terms a+total) 0 rows+
 fold_right(fun a total=>order_progress_row_budget program site a+total) 0 rows.
Theorem cfg_count_rows_bound program exit initial rows entry refs sites terms offsets upper ranks cap :
 snd(fst(cfg_count_result_detailed program exit initial rows entry refs sites terms offsets upper ranks cap))<=
 order_count_rows_budget program (indexed_site sites) terms rows.
Proof.
 unfold cfg_count_result_detailed;cbn zeta.
 rewrite invariant_array_of_lists_work_reference.
 destruct(Nat.eqb _ _);[|cbn;lia].
 destruct(invariant_array_of_lists entry rows refs);[|cbn;lia].
 destruct(fst(invariant_array_detailed _ _ _));cbn [fst snd];try lia.
 pose proof(order_potential_work_linear program initial rows (indexed_site sites) terms (indexed_offset offsets) upper) as Hp.
 pose proof(order_progress_work_linear program exit rows (indexed_site sites)(indexed_offset ranks) cap) as Hr.
 destruct(fst(order_potential_work _ _ _ _ _ _ _));cbn [fst snd];
 unfold order_count_rows_budget;lia.
Qed.
Theorem cfg_count_invariant_bound program exit initial rows entry refs sites terms offsets upper ranks cap :
 local_work_units(snd(cfg_count_result_detailed program exit initial rows entry refs sites terms offsets upper ranks cap))<=
 3+5*List.length rows+3*invariant_list_coverage_slots refs.
Proof.
 unfold cfg_count_result_detailed;cbn zeta.
 rewrite invariant_array_of_lists_work_reference.
 destruct(Nat.eqb _ _);[|apply Nat.le_0_l].
 destruct(invariant_array_of_lists entry rows refs) as [arrays|] eqn:Ha;
 [|apply Nat.le_0_l].
 cbn [snd].
 pose proof(invariant_array_detailed_bound _ _ (order_indexed_ops program exit initial) tt arrays) as H.
 change (local_work_units(snd(invariant_array_detailed (order_indexed_ops program exit initial) tt arrays))<=
 3+5*count_array_length(invariant_array_annotations arrays)+3*invariant_array_coverage_slots arrays) in H.
 destruct(@invariant_array_of_lists_lengths _ entry rows refs arrays Ha) as [Hlen _].
 rewrite Hlen,(@invariant_array_of_lists_slots _ entry rows refs arrays Ha) in H;exact H.
Qed.
Print Assumptions cfg_count_rows_bound.
Print Assumptions cfg_count_invariant_bound.
From WcetProof Require Import MemoryCountWork MemoryPipelineDiagnostic AssemblyMemoryCFG.
Definition memory_scan_budget {A} (evidence:invariant_evidence A) (row_budget:A->nat) :=
 S(annotation_count evidence)+fold_right(fun i total=>
 (match bounded_annotation evidence i with None=>1|Some a=>S(row_budget a) end)+total)
 0(seq 0(annotation_count evidence)).
Lemma memory_scan_work_bound p evidence check row_budget :
 (forall a,snd(check a)<=row_budget a) ->
 snd(memory_count_rows_work p evidence check)<=memory_scan_budget evidence row_budget.
Proof.
 intro H;unfold memory_scan_budget;apply memory_count_rows_work_bound.
 intros i _;unfold memory_count_index_work.
 destruct(bounded_annotation evidence i) as [a|];cbn [snd];[specialize(H a);lia|lia].
Qed.
Lemma memory_potential_scan_bound p evidence site terms offset upper :
 snd(memory_potential_work p evidence site terms offset upper)<=
 memory_scan_budget evidence(memory_potential_row_budget p terms).
Proof. unfold memory_potential_work;cbn [snd];apply memory_scan_work_bound;apply memory_potential_row_work_bound. Qed.
Lemma memory_progress_scan_bound p evidence site rank cap :
 snd(memory_progress_work p evidence site rank cap)<=
 memory_scan_budget evidence(memory_progress_row_budget p site).
Proof. unfold memory_progress_work;cbn [snd];apply memory_scan_work_bound;apply memory_progress_row_work_bound. Qed.
Definition memory_count_rows_budget p evidence site terms :=
 memory_scan_budget evidence(memory_potential_row_budget p terms)+
 memory_scan_budget evidence(memory_progress_row_budget p site).
Theorem memory_count_rows_bound p evidence sites terms offsets upper ranks cap :
 snd(fst(memory_count_result_detailed p evidence sites terms offsets upper ranks cap))<=
 memory_count_rows_budget p evidence (indexed_site sites) terms.
Proof.
 unfold memory_count_result_detailed;cbn zeta.
 destruct(fst(invariant_detailed _ _ _));cbn [fst snd];try lia.
 pose proof(memory_potential_scan_bound p evidence (indexed_site sites) terms (indexed_offset offsets) upper) as Hp.
 pose proof(memory_progress_scan_bound p evidence (indexed_site sites)(indexed_offset ranks) cap) as Hr.
 destruct(fst(memory_potential_work _ _ _ _ _ _));cbn [fst snd];
 unfold memory_count_rows_budget.
 - apply Nat.add_le_mono;assumption.
 - eapply Nat.le_trans;[exact Hp|apply Nat.le_add_r].
Qed.
Theorem memory_count_invariant_bound p evidence sites terms offsets upper ranks cap :
 local_work_units(snd(memory_count_result_detailed p evidence sites terms offsets upper ranks cap))<=
 3+5*annotation_count evidence+3*coverage_slots_for evidence(seq 0(annotation_count evidence)).
Proof. unfold memory_count_result_detailed;cbn [snd];apply invariant_detailed_bound. Qed.
Print Assumptions memory_count_rows_bound.
Print Assumptions memory_count_invariant_bound.
