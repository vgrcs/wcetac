(* SPDX-License-Identifier: BSD-3-Clause
   One executed traversal retains structural work and separate timing-domain
   invocation budgets, preserving all old verdicts and structural counters. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import Invariant InvariantArray Flow LabelledFlowWork
 TimingRowsWork CountListWork TimingOperationWork.
Local Open Scope nat_scope.
Definition timing_edge_detailed {L}(charge:L->Q)edges (project:nat->nat) source target label dimension :=
 match invariant_array_lookup edges dimension with
 |None=>((false,1),0)
 |Some edge=>((Nat.eqb(flow_source edge)(project source)&&
 Nat.eqb(flow_target edge)(project target)&&Qle_bool(charge label)(inject_Z(flow_cost edge)),7),1)
 end.
Lemma timing_edge_detailed_reference L (charge:L->Q)edges project source target label dimension :
 fst(timing_edge_detailed charge edges project source target label dimension)=
 labelled_flow_edge_work charge edges project source target label dimension.
Proof. unfold timing_edge_detailed,labelled_flow_edge_work;destruct(invariant_array_lookup edges dimension);reflexivity. Qed.
Lemma timing_edge_detailed_bound L (charge:L->Q)edges project source target label dimension :
 snd(timing_edge_detailed charge edges project source target label dimension)<=1.
Proof. unfold timing_edge_detailed;destruct(invariant_array_lookup edges dimension);cbn;lia. Qed.
Fixpoint timing_outputs_detailed {A L}(charge:L->Q)edges project source
 (outputs:list(A*L))(refs:list(option nat))(dimensions:list nat):=(
 match outputs,refs,dimensions with
 |nil,nil,nil=>((true,1),0)
 |output::rest,Some target::targets,dimension::dims=>
 let head:=timing_edge_detailed charge edges project source target(snd output)dimension in
 if fst(fst head)then let tail:=timing_outputs_detailed charge edges project source rest targets dims in
 ((fst(fst tail),S(snd(fst head)+snd(fst tail))),snd head+snd tail)
 else((false,S(snd(fst head))),snd head)
 |_,_,_=>((false,1),0)end).
Theorem timing_outputs_detailed_reference A L(charge:L->Q)edges project source (outputs:list(A*L))refs dimensions :
 fst(timing_outputs_detailed charge edges project source outputs refs dimensions)=
 labelled_flow_outputs_work charge edges project source outputs refs dimensions.
Proof.
 revert refs dimensions;induction outputs as[|output rest IH];intros[|[target|]refs][|dimension dims];try reflexivity.
 cbn [timing_outputs_detailed labelled_flow_outputs_work].
 rewrite timing_edge_detailed_reference.
 destruct(labelled_flow_edge_work charge edges project source target(snd output)dimension)as[[|]w];cbn [fst snd];[rewrite IH|];reflexivity.
Qed.
Theorem timing_outputs_detailed_bound A L(charge:L->Q)edges project source (outputs:list(A*L))refs dimensions :
 snd(timing_outputs_detailed charge edges project source outputs refs dimensions)<=length dimensions.
Proof.
 revert refs dimensions;induction outputs as[|output rest IH];intros[|[target|]refs][|dimension dims];try(cbn;lia).
 cbn [timing_outputs_detailed].
 pose proof(timing_edge_detailed_bound L charge edges project source target(snd output)dimension)as H.
 destruct(fst(fst(timing_edge_detailed charge edges project source target(snd output)dimension)));cbn [snd length];[specialize(IH refs dims)|];lia.
Qed.
Definition timing_row_detailed {A L}(successors:A->option(list(A*L)))(terminal:A->bool)
 (charge:L->Q)(evidence:invariant_evidence A)edges project exit dimensions source :=
 match bounded_annotation evidence source,coverage_at evidence source,dimensions source with
 |Some a,Some refs,Some dims=>match successors a with
 |None=>((false,4),TimingOperationWork 1 0 0)
 |Some outputs=>let checked:=timing_outputs_detailed charge edges project source outputs refs dims in
 (((if terminal a then Nat.eqb(project source)exit else true)&&fst(fst checked),8+snd(fst checked)),
 TimingOperationWork 1 1(snd checked))end
 |_,_,_=>((false,3),timing_operation_zero)end.
Theorem timing_row_detailed_reference A L successors terminal(charge:L->Q)(evidence:invariant_evidence A)edges project exit dimensions source :
 fst(timing_row_detailed successors terminal charge evidence edges project exit dimensions source)=
 timing_row_work successors terminal charge evidence edges project exit dimensions source.
Proof.
 unfold timing_row_detailed,timing_row_work.
 destruct(bounded_annotation evidence source),(coverage_at evidence source),(dimensions source);try reflexivity.
 destruct(successors a);[|reflexivity].
 cbn [fst];rewrite timing_outputs_detailed_reference;reflexivity.
Qed.
Theorem timing_row_detailed_cost_bound prices A L successors terminal(charge:L->Q)(evidence:invariant_evidence A)edges project exit dimensions source :
 timing_operation_cost prices(snd(timing_row_detailed successors terminal charge evidence edges project exit dimensions source))<=
 timing_successors prices+timing_terminals prices+timing_charges prices*timing_dimensions_size dimensions source.
Proof.
 unfold timing_row_detailed,timing_dimensions_size.
 destruct(bounded_annotation evidence source)as[a|],(coverage_at evidence source)as[refs|],(dimensions source)as[dims|];
 try(rewrite timing_operation_cost_zero;lia).
 destruct(successors a)as[outputs|].
 - pose proof(timing_outputs_detailed_bound A L charge edges project source outputs refs dims)as H.
   unfold timing_operation_cost;cbn [snd timing_successors timing_terminals timing_charges];nia.
 - unfold timing_operation_cost;cbn;nia.
Qed.
Fixpoint timing_rows_detailed {A L}successors terminal(charge:L->Q)(evidence:invariant_evidence A)edges project exit dimensions indices :=
 match indices with
 |nil=>((true,1),timing_operation_zero)
 |source::rest=>let head:=timing_row_detailed successors terminal charge evidence edges project exit dimensions source in
 if fst(fst head)then let tail:=timing_rows_detailed successors terminal charge evidence edges project exit dimensions rest in
 ((fst(fst tail),S(snd(fst head)+snd(fst tail))),timing_operation_add(snd head)(snd tail))
 else((false,S(snd(fst head))),snd head)end.
Theorem timing_rows_detailed_reference A L successors terminal(charge:L->Q)(evidence:invariant_evidence A)edges project exit dimensions indices :
 fst(timing_rows_detailed successors terminal charge evidence edges project exit dimensions indices)=
 timing_rows_work successors terminal charge evidence edges project exit dimensions indices.
Proof.
 unfold timing_rows_work;induction indices as[|source rest IH];[reflexivity|].
 cbn [timing_rows_detailed count_list_check_work];rewrite timing_row_detailed_reference.
 destruct(timing_row_work successors terminal charge evidence edges project exit dimensions source)as[[|]w];cbn [fst snd];[rewrite IH;destruct(count_list_check_work (timing_row_work successors terminal charge evidence edges project exit dimensions)rest)|];reflexivity.
Qed.
Theorem timing_rows_detailed_cost_bound prices A L successors terminal(charge:L->Q)(evidence:invariant_evidence A)edges project exit dimensions indices :
 timing_operation_cost prices(snd(timing_rows_detailed successors terminal charge evidence edges project exit dimensions indices))<=
 (timing_successors prices+timing_terminals prices)*length indices+
 timing_charges prices*fold_right(fun source total=>timing_dimensions_size dimensions source+total)0 indices.
Proof.
 induction indices as[|source rest IH];[rewrite timing_operation_cost_zero;cbn;lia|].
 cbn [timing_rows_detailed].
 pose proof(timing_row_detailed_cost_bound prices A L successors terminal charge evidence edges project exit dimensions source)as H.
 destruct(fst(fst(timing_row_detailed successors terminal charge evidence edges project exit dimensions source)));cbn [snd length fold_right];
 [rewrite timing_operation_cost_add|];nia.
Qed.
Print Assumptions timing_rows_detailed_reference.
Print Assumptions timing_rows_detailed_cost_bound.
