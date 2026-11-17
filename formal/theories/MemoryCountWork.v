(* SPDX-License-Identifier: BSD-3-Clause
   Count/progress traversal accounting for memory annotations. Admission,
   effect generation, lookup, allocation and arithmetic costs remain separate.
   No invariant-checking work is measured by this module. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import CountListWork MemoryCountLookup Invariant
 AssemblyValues AssemblyOrderValues AssemblyMemoryCFG AssemblyMemoryPotential
 AssemblyAffineForm PotentialLookup.
Local Open Scope Z_scope.

Definition memory_potential_row_work p (site:Z->bool) terms (offset:Z->Z) a :=
 let nonnegative := (0 <=? affine_lower terms (value_registers (order_value_core (fst a))) +
 offset (value_pc (order_value_core (fst a)))) in
 match memory_affine_effects p terms a with
 | None => (false,1%nat)
 | Some effects =>
 let '(valid,work) := count_list_check_work
  (fun e => (fst e + offset (snd e) + indexed_charge site (value_pc (order_value_core (fst a))) <=?
             offset (value_pc (order_value_core (fst a))),1%nat)) effects in
 (nonnegative && valid,S work)
 end.
Theorem memory_potential_row_work_reference p site terms offset a :
 fst (memory_potential_row_work p site terms offset a) = memory_lookup_potential_row p site terms offset a.
Proof.
 unfold memory_potential_row_work,memory_lookup_potential_row.
 destruct (memory_affine_effects p terms a) as [effects|]; [|now rewrite Bool.andb_false_r].
 pose proof (count_list_check_reference
  (fun e => (fst e + offset (snd e) + indexed_charge site (value_pc (order_value_core (fst a))) <=?
             offset (value_pc (order_value_core (fst a))),1%nat)) effects) as H.
 destruct (count_list_check_work _ effects); simpl in *; now rewrite H.
Qed.

Definition memory_progress_row_work p (site:Z->bool) (rank:Z->Z) cap a :=
 let pc := value_pc (order_value_core (fst a)) in
 let bounded := (0 <=? rank pc) && (rank pc <=? cap) in
 if site pc then (bounded,1%nat) else
 match memory_cfg_outputs p a with
 | None => (false,1%nat)
 | Some outputs =>
 let '(valid,work) := count_list_check_work
  (fun b => (rank (value_pc (order_value_core (fst b))) <? rank pc,1%nat)) outputs in
 (bounded && valid,S work)
 end.
Theorem memory_progress_row_work_reference p site rank cap a :
 fst (memory_progress_row_work p site rank cap a) = memory_lookup_progress_row p site rank cap a.
Proof.
 unfold memory_progress_row_work,memory_lookup_progress_row.
 destruct (site (value_pc (order_value_core (fst a)))); [now rewrite Bool.andb_true_r|].
 destruct (memory_cfg_outputs p a) as [outputs|]; [|now rewrite Bool.andb_false_r].
 pose proof (count_list_check_reference
  (fun b => (rank (value_pc (order_value_core (fst b))) <?
             rank (value_pc (order_value_core (fst a))),1%nat)) outputs) as H.
 destruct (count_list_check_work
  (fun b => (rank (value_pc (order_value_core (fst b))) <?
             rank (value_pc (order_value_core (fst a))),1%nat)) outputs); simpl in *; now rewrite H.
Qed.

(* The count checker already requires annotation admission. This adapter
   preserves that test and records only the row traversal, not admission cost. *)
Definition memory_count_index_work p evidence check i :=
 match bounded_annotation evidence i with
 | None => (false,1%nat)
 | Some a => let result := check a in
   (memory_cfg_admitted p a && fst result,S (snd result))
 end.
Definition memory_count_rows_work p evidence check :=
 count_list_check_work (memory_count_index_work p evidence check)
   (seq 0 (annotation_count evidence)).
Theorem memory_count_rows_work_reference p evidence check reference :
 (forall a, fst (check a) = reference a) ->
 fst (memory_count_rows_work p evidence check) =
 forallb (fun i => match bounded_annotation evidence i with None=>false
 | Some a => memory_cfg_admitted p a && reference a end)
 (seq 0 (annotation_count evidence)).
Proof.
 intro H; unfold memory_count_rows_work; rewrite count_list_check_reference.
 apply lookup_forallb_ext; intro i; unfold memory_count_index_work.
 destruct (bounded_annotation evidence i); [simpl; now rewrite H|reflexivity].
Qed.
Theorem memory_count_rows_work_bound p evidence check bound :
 (forall i, In i (seq 0 (annotation_count evidence)) ->
   (snd (memory_count_index_work p evidence check i) <= bound i)%nat) ->
 (snd (memory_count_rows_work p evidence check) <=
 S (annotation_count evidence) + fold_right (fun i total => bound i + total)%nat
 0%nat (seq 0 (annotation_count evidence)))%nat.
Proof.
 intro H; unfold memory_count_rows_work.
 pose proof (count_list_check_local_bound (memory_count_index_work p evidence check)
 bound (seq 0 (annotation_count evidence)) H) as B.
 now rewrite length_seq in B.
Qed.

Definition memory_potential_work p evidence site terms offset upper :=
 let result := memory_count_rows_work p evidence (memory_potential_row_work p site terms offset) in
 (affine_valid terms &&
 (affine_upper terms (value_registers (order_value_core (fst (memory_cfg_entry p)))) +
 offset (value_pc (order_value_core (fst (memory_cfg_entry p)))) <=? upper) && fst result,snd result).
Theorem memory_potential_work_reference p evidence site terms offset upper :
 fst (memory_potential_work p evidence site terms offset upper) =
 memory_lookup_potential p evidence site terms offset upper.
Proof.
 unfold memory_potential_work,memory_lookup_potential; cbn [fst].
 rewrite (memory_count_rows_work_reference p evidence _ _
   (memory_potential_row_work_reference p site terms offset)); reflexivity.
Qed.
Definition memory_progress_work p evidence site rank cap :=
 let result := memory_count_rows_work p evidence (memory_progress_row_work p site rank cap) in
 ((0 <=? cap) && (match memory_cfg_image p (memory_cfg_exit p) with None=>true|Some _=>false end) &&
 fst result,snd result).
Theorem memory_progress_work_reference p evidence site rank cap :
 fst (memory_progress_work p evidence site rank cap) = memory_lookup_progress p evidence site rank cap.
Proof.
 unfold memory_progress_work,memory_lookup_progress; cbn [fst].
 rewrite (memory_count_rows_work_reference p evidence _ _
   (memory_progress_row_work_reference p site rank cap)); reflexivity.
Qed.
Print Assumptions memory_potential_row_work_reference.
Print Assumptions memory_progress_row_work_reference.
Print Assumptions memory_count_rows_work_bound.
Print Assumptions memory_potential_work_reference.
Print Assumptions memory_progress_work_reference.

Lemma memory_count_unit_bound A (predicate:A->bool) rows :
 (snd (count_list_check_work (fun x => (predicate x,1%nat)) rows) <=
  S (2 * length rows))%nat.
Proof.
 pose proof (count_list_check_bound (fun x => (predicate x,1%nat)) rows) as H.
 assert (count_list_local_work (fun x => (predicate x,1%nat)) rows = length rows).
 { clear H. induction rows; simpl; congruence. }
 rewrite H0 in H; lia.
Qed.
Definition memory_potential_row_budget p terms a :=
 match memory_affine_effects p terms a with
 | None=>1%nat | Some effects=>(2 + 2 * length effects)%nat end.
Theorem memory_potential_row_work_bound p site terms offset a :
 (snd (memory_potential_row_work p site terms offset a) <=
 memory_potential_row_budget p terms a)%nat.
Proof.
 unfold memory_potential_row_work,memory_potential_row_budget.
 destruct (memory_affine_effects p terms a) as [effects|]; [|simpl; lia].
 pose proof (@memory_count_unit_bound _
 (fun e => fst e + offset (snd e) + indexed_charge site (value_pc (order_value_core (fst a))) <=?
             offset (value_pc (order_value_core (fst a)))) effects) as H.
 destruct (count_list_check_work _ effects); simpl in *; lia.
Qed.
Definition memory_progress_row_budget p (site:Z->bool) a :=
 if site (value_pc (order_value_core (fst a))) then 1%nat else
 match memory_cfg_outputs p a with
 | None=>1%nat | Some outputs=>(2 + 2 * length outputs)%nat end.
Theorem memory_progress_row_work_bound p site rank cap a :
 (snd (memory_progress_row_work p site rank cap a) <=
 memory_progress_row_budget p site a)%nat.
Proof.
 unfold memory_progress_row_work,memory_progress_row_budget.
 destruct (site (value_pc (order_value_core (fst a)))); [simpl; lia|].
 destruct (memory_cfg_outputs p a) as [outputs|]; [|simpl; lia].
 pose proof (@memory_count_unit_bound _
 (fun b => rank (value_pc (order_value_core (fst b))) <?
             rank (value_pc (order_value_core (fst a)))) outputs) as H.
 destruct (count_list_check_work
 (fun b => (rank (value_pc (order_value_core (fst b))) <?
             rank (value_pc (order_value_core (fst a))),1%nat)) outputs); simpl in *; now apply le_n_S.
Qed.
Print Assumptions memory_potential_row_work_bound.
Print Assumptions memory_progress_row_work_bound.
