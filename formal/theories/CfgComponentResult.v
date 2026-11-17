(* SPDX-License-Identifier: BSD-3-Clause
   Component diagnostics reuse local checking, with no convergence or optimizer. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import Invariant InvariantArray InvariantResult InvariantDetailedWork AssemblyValues AssemblyOrderValues
 AssemblyOrderIndexed AssemblyOrderIndexedTotal AssemblyOrderPotential AssemblyOrderProgress
 FlowCheckWork OrderCountWork PotentialLookup OrderCountLookup AssemblyAffineForm AssemblyAffinePotential AssemblyPotentialBase Flow FlowArray
 CfgFlowArrayBinding CfgFlowBinding LabelledFlowArray CfgLocalClosure LocalRoundTiming.
Import ListNotations.
Inductive cfg_component := CfgInput | CfgShape | CfgAllocation | CfgInitial | CfgInvariant |
 CfgValueInvariant | CfgPotential | CfgProgress | CfgTiming | CfgCapacity | CfgLP |
 CfgDocumentLimit | CfgWorkLimit | CfgIdentity | CfgEncoding.
Inductive cfg_component_result := CfgComponentValid | CfgComponentInvalid (part:cfg_component) | CfgComponentUnknown (part:cfg_component).
Definition cfg_component_bool r := match r with CfgComponentValid=>true | _=>false end.
Definition cfg_invariant_result part result := match result with
 | InvariantValid=>CfgComponentValid | InvariantInvalid=>CfgComponentInvalid part
 | InvariantUnsupported=>CfgComponentUnknown part end.
Definition cfg_count_result_unmeasured program exit initial rows entry refs sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 if Nat.eqb (length rows) (length refs) then
 match invariant_array_of_lists entry rows refs with
 | None=>CfgComponentUnknown CfgAllocation
 | Some arrays=>match check_invariant_array_result (order_indexed_ops program exit initial) tt arrays with
 | InvariantInvalid=>CfgComponentInvalid CfgValueInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgValueInvariant
 | InvariantValid=>
 if order_lookup_potential program initial rows site terms offset upper then
 if order_lookup_progress program exit rows site rank cap then CfgComponentValid
 else CfgComponentInvalid CfgProgress else CfgComponentInvalid CfgPotential end end
 else CfgComponentInvalid CfgValueInvariant.
(* Only count/progress row traversal is measured here. Value-invariant work,
   allocation, lookup construction, and arithmetic costs remain separate. *)
Definition cfg_count_result_work_legacy program exit initial rows entry refs sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 if Nat.eqb (length rows) (length refs) then
 match invariant_array_of_lists entry rows refs with
 | None=>(CfgComponentUnknown CfgAllocation,0%nat)
 | Some arrays=>match check_invariant_array_result (order_indexed_ops program exit initial) tt arrays with
 | InvariantInvalid=>(CfgComponentInvalid CfgValueInvariant,0%nat)
 | InvariantUnsupported=>(CfgComponentUnknown CfgValueInvariant,0%nat)
 | InvariantValid=>
 let potential:=order_potential_work program initial rows site terms offset upper in
 if fst potential then
 let progress:=order_progress_work program exit rows site rank cap in
 (if fst progress then CfgComponentValid else CfgComponentInvalid CfgProgress,
  (snd potential + snd progress)%nat)
 else (CfgComponentInvalid CfgPotential,snd potential) end end
 else (CfgComponentInvalid CfgValueInvariant,0%nat).
From WcetProof Require Import TableConstructionWork.
Definition cfg_count_result_detailed program exit initial rows entry refs sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 if Nat.eqb (length rows) (length refs) then
 match fst(invariant_array_of_lists_work entry rows refs) with
 | None=>((CfgComponentUnknown CfgAllocation,0%nat),local_work_zero)
 | Some arrays=>let invariant:=invariant_array_detailed (order_indexed_ops program exit initial) tt arrays in
 (match fst invariant with
 | InvariantInvalid=>(CfgComponentInvalid CfgValueInvariant,0%nat)
 | InvariantUnsupported=>(CfgComponentUnknown CfgValueInvariant,0%nat)
 | InvariantValid=>
 let potential:=order_potential_work program initial rows site terms offset upper in
 if fst potential then
 let progress:=order_progress_work program exit rows site rank cap in
 (if fst progress then CfgComponentValid else CfgComponentInvalid CfgProgress,
  (snd potential + snd progress)%nat)
 else (CfgComponentInvalid CfgPotential,snd potential) end,snd invariant) end
 else ((CfgComponentInvalid CfgValueInvariant,0%nat),local_work_zero).
Definition cfg_count_result_work program exit initial rows entry refs sites terms offsets upper ranks cap :=
 fst (cfg_count_result_detailed program exit initial rows entry refs sites terms offsets upper ranks cap).
Theorem cfg_count_result_detailed_reference program exit initial rows entry refs sites terms offsets upper ranks cap :
 cfg_count_result_work program exit initial rows entry refs sites terms offsets upper ranks cap =
 cfg_count_result_work_legacy program exit initial rows entry refs sites terms offsets upper ranks cap.
Proof.
 unfold cfg_count_result_work,cfg_count_result_detailed,cfg_count_result_work_legacy; cbn zeta.
 rewrite invariant_array_of_lists_work_reference.
 destruct (Nat.eqb (length rows) (length refs)); [|reflexivity].
 destruct (invariant_array_of_lists entry rows refs) as [arrays|]; [|reflexivity].
 cbn [fst]; rewrite invariant_array_detailed_refines; reflexivity.
Qed.
Definition cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap :=
 fst (cfg_count_result_work program exit initial rows entry refs sites terms offsets upper ranks cap).

Theorem cfg_count_result_work_reference program exit initial rows entry refs sites terms offsets upper ranks cap :
 cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap =
 cfg_count_result_unmeasured program exit initial rows entry refs sites terms offsets upper ranks cap.
Proof.
 unfold cfg_count_result; rewrite cfg_count_result_detailed_reference.
 unfold cfg_count_result_work_legacy,cfg_count_result_unmeasured; cbn zeta.
 destruct (Nat.eqb (length rows) (length refs)); [|reflexivity].
 destruct (invariant_array_of_lists entry rows refs) as [arrays|]; [|reflexivity].
 destruct (check_invariant_array_result (order_indexed_ops program exit initial) tt arrays); try reflexivity.
 rewrite order_potential_work_reference,order_progress_work_reference.
 destruct (order_lookup_potential program initial rows (indexed_site sites) terms (indexed_offset offsets) upper); [|reflexivity].
 destruct (order_lookup_progress program exit rows (indexed_site sites) (indexed_offset ranks) cap); reflexivity.
Qed.

Theorem cfg_count_result_refines program exit initial rows entry refs sites terms offsets upper ranks cap :
 cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap=CfgComponentValid ->
 order_indexed_total_check program exit initial rows entry refs sites terms offsets upper ranks cap=true.
Proof.
 rewrite cfg_count_result_work_reference.
 unfold cfg_count_result_unmeasured; cbn zeta.
 rewrite order_lookup_potential_reference,order_lookup_progress_reference.
 destruct (Nat.eqb (length rows) (length refs)); [|discriminate].
 destruct (invariant_array_of_lists entry rows refs) as [arrays|] eqn:Ha; [|discriminate].
 destruct (check_invariant_array_result (order_indexed_ops program exit initial) tt arrays) eqn:Hv; try discriminate.
 destruct (affine_valid terms && (affine_upper terms (value_registers (order_value_core initial))+
 potential_offset offsets (value_pc (order_value_core initial)) <=? upper)%Z &&
 forallb (order_potential_row program sites terms offsets) rows) eqn:Hp; [|discriminate].
 destruct (order_progress_check program exit rows sites ranks cap) eqn:Hr; [|discriminate]. intros _.
 assert (Hvalue:order_indexed_check program exit initial rows entry refs=true).
 { unfold order_indexed_check,check_invariant_indexed,check_invariant_indexed_with_work.
   rewrite Ha. change (check_invariant_array (order_indexed_ops program exit initial) tt arrays=true).
   rewrite <-check_invariant_array_result_refines,Hv; reflexivity. }
 rewrite order_indexed_total_reference,Hvalue,Hr.
 rewrite !andb_true_iff in Hp; destruct Hp as [[Ht Hu] Hrows].
 rewrite Ht,Hu,Hrows; reflexivity.
Qed.
Definition cfg_timing_result_legacy p evidence delay graph project dimensions :=
 match labelled_flow_edges graph with
 | None=>CfgComponentUnknown CfgAllocation
 | Some edges=>if Nat.eqb (project (entry_reference evidence)) (flow_entry graph) &&
 forallb (cfg_flow_array_row_ok p evidence delay graph edges project dimensions) (seq 0 (annotation_count evidence))
 then CfgComponentValid else CfgComponentInvalid CfgTiming end.
From WcetProof Require Import TimingInstanceWork.
Definition cfg_timing_result_work p evidence delay graph project dimensions :=
 match labelled_flow_edges graph with
 | None=>(CfgComponentUnknown CfgAllocation,1%nat)
 | Some edges=>if Nat.eqb (project (entry_reference evidence)) (flow_entry graph) then
 let rows:=cfg_timing_rows_work p evidence delay graph edges project dimensions (seq 0 (annotation_count evidence)) in
 (if fst rows then CfgComponentValid else CfgComponentInvalid CfgTiming,S(snd rows))
 else (CfgComponentInvalid CfgTiming,1%nat) end.
Definition cfg_timing_result p evidence delay graph project dimensions :=
 fst (cfg_timing_result_work p evidence delay graph project dimensions).
Theorem cfg_timing_result_work_reference p evidence delay graph project dimensions :
 cfg_timing_result p evidence delay graph project dimensions =
 cfg_timing_result_legacy p evidence delay graph project dimensions.
Proof.
 unfold cfg_timing_result,cfg_timing_result_work,cfg_timing_result_legacy.
 destruct (labelled_flow_edges graph) as [edges|]; [|reflexivity].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph)); [|reflexivity].
 cbn [fst andb]; rewrite cfg_timing_rows_work_reference; reflexivity.
Qed.
Theorem cfg_timing_result_refines p evidence delay graph project dimensions :
 cfg_timing_result p evidence delay graph project dimensions=CfgComponentValid ->
 cfg_flow_binding_indexed_ok p evidence delay graph project dimensions=true.
Proof.
 rewrite cfg_timing_result_work_reference.
 unfold cfg_timing_result_legacy,cfg_flow_binding_indexed_ok.
 destruct (labelled_flow_edges graph); [|discriminate].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph) &&
 forallb (cfg_flow_array_row_ok p evidence delay graph a project dimensions) (seq 0 (annotation_count evidence))); discriminate || reflexivity.
Qed.
Definition cfg_lp_result_work graph witness :=
 let '(result,work):=flow_complete_check_work graph witness in
 (match result with FlowCheckedValid=>CfgComponentValid
 |FlowCheckedInvalid=>CfgComponentInvalid CfgLP
 |FlowCheckedAllocation=>CfgComponentUnknown CfgAllocation end,work).
Definition cfg_lp_result graph witness:=fst(cfg_lp_result_work graph witness).
Theorem cfg_lp_result_refines graph witness : cfg_lp_result graph witness=CfgComponentValid -> check_flow_indexed graph witness=true.
Proof.
 unfold cfg_lp_result,cfg_lp_result_work.
 pose proof(flow_complete_check_refines graph witness)as Href;unfold flow_complete_check in Href.
 destruct(flow_complete_check_work graph witness)as[result work];destruct result;cbn in *;try discriminate.
 intro H;symmetry;exact Href.
Qed.
