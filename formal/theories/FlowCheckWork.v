(* SPDX-License-Identifier: BSD-3-Clause
   Composed measured LP checking. Visits and requested initialization slots
   are structural units; rational/index bit costs remain separate. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import Flow FlowArray CountArray ArrayConstructionWork FlowShapeWork FlowConversionWork.
Local Open Scope nat_scope.
Fixpoint flow_vertex_indices start count : list nat*nat :=
 match count with O=>(nil,1) |S rest=>
 let '(indices,work):=flow_vertex_indices (S start) rest in (cons start indices,S work) end.
Lemma flow_vertex_indices_exact start count :
 flow_vertex_indices start count=(seq start count,S count).
Proof. revert start;induction count;intro start;cbn;[reflexivity|now rewrite IHcount]. Qed.
Definition flow_shape_known vertices edges w initial :=
 Nat.eqb(flow_array_length(flow_array_columns w))edges &&
 Nat.eqb(flow_array_length(flow_array_primal w))edges &&
 Nat.eqb(flow_array_length(flow_array_lower w))edges &&
 Nat.eqb(flow_array_length(flow_array_upper w))edges &&
 Nat.eqb(flow_array_length(flow_array_potential w))vertices &&
 Nat.eqb(flow_array_length(flow_array_balances initial))vertices &&
 Nat.eqb(flow_array_length(flow_array_seen initial))edges.
Lemma flow_shape_known_reference g w initial :
 flow_shape_known(flow_vertices g)(flow_size g)w initial=flow_array_shape_ok g w initial.
Proof. reflexivity. Qed.
Record flow_scan_work := FlowScanWork {
 scan_edge_length_nodes:nat;
 scan_allocation_calls:nat;
 scan_initialization_slots:nat;
 scan_vertex_list_nodes:nat;
 scan_edge_steps:nat;
 scan_vertex_steps:nat
}.
Definition flow_scan_units work :=
 scan_edge_length_nodes work+scan_allocation_calls work+scan_initialization_slots work+
 scan_vertex_list_nodes work+scan_edge_steps work+scan_vertex_steps work.
Definition flow_scan_zero:=FlowScanWork 0 0 0 0 0 0.
Definition flow_scan_checked g w : (bool*bool)*flow_scan_work :=
 let '(edge_count,length_work):=construction_length(flow_edges g) in
 let initial:=flow_array_initial(flow_vertices g)edge_count in
 let shape:=flow_shape_known(flow_vertices g)edge_count w initial in
 let result:=flow_array_scan(flow_vertices g)w(flow_edges g)0 initial in
 let '(indices,index_work):=flow_vertex_indices 0(flow_vertices g) in
 let vertices:=count_scan_with_work
 (fun v=>(Qeq_bool(flow_array_get(flow_array_balances result)v)(flow_supply g v),1))indices in
 ((shape,
 Nat.ltb(flow_entry g)(flow_vertices g) && Nat.ltb(flow_exit g)(flow_vertices g) &&
 negb(Nat.eqb(flow_entry g)(flow_exit g)) && shape && flow_array_scan_ok result && fst vertices &&
 Qeq_bool(flow_array_primal_sum result)
 (flow_array_p w(flow_entry g)-flow_array_p w(flow_exit g)+flow_array_dual_sum result)%Q &&
 Qeq_bool(flow_array_claimed w)(flow_array_primal_sum result)),
 FlowScanWork length_work 2 (flow_vertices g+edge_count) index_work
 (flow_array_edge_visits result)(snd vertices)).
Theorem flow_scan_checked_refines g w :
 fst(flow_scan_checked g w)=
 (flow_array_shape_ok g w(flow_array_initial(flow_vertices g)(flow_size g)),check_flow_array g w).
Proof.
 unfold flow_scan_checked;rewrite construction_length_exact,flow_vertex_indices_exact.
 cbn zeta;cbn [fst].
 rewrite flow_shape_known_reference,count_scan_with_work_boolean;reflexivity.
Qed.
Theorem flow_scan_work_exact g w :
 snd(flow_scan_checked g w)=FlowScanWork (flow_size g+1) 2 (flow_vertices g+flow_size g)
 (flow_vertices g+1) (flow_size g) (flow_vertices g).
Proof.
 unfold flow_scan_checked;rewrite construction_length_exact,flow_vertex_indices_exact.
 cbn zeta;cbn [snd].
 rewrite flow_array_scan_visits.
 rewrite(count_scan_with_work_uniform _ _ _ 1)by reflexivity.
 rewrite length_seq;cbn [flow_array_initial flow_array_edge_visits];unfold flow_size;f_equal;lia.
Qed.
Corollary flow_scan_units_exact g w :
 flow_scan_units(snd(flow_scan_checked g w))=3*flow_size g+3*flow_vertices g+4.
Proof. rewrite flow_scan_work_exact;unfold flow_scan_units;cbn;lia. Qed.
Inductive flow_checked_result := FlowCheckedValid | FlowCheckedInvalid | FlowCheckedAllocation.
Record flow_check_work := FlowCheckWork {
 check_pre_shape_nodes:nat;
 check_conversion:flow_conversion_work;
 check_scan:flow_scan_work
}.
Definition flow_conversion_zero:=FlowConversionWork 0 0 construction_zero.
Definition flow_check_units work := check_pre_shape_nodes work+
 flow_conversion_units(check_conversion work)+flow_scan_units(check_scan work).
Definition flow_complete_check_work g w : flow_checked_result*flow_check_work :=
 let '(shape,shape_work):=flow_input_shape_work g w in
 if shape then
 let '(converted,conversion_work):=flow_array_witness_of_list_work g w in
 match converted with
 |None=>(FlowCheckedAllocation,FlowCheckWork shape_work conversion_work flow_scan_zero)
 |Some arrays=>let '((admitted,valid),scan_work):=flow_scan_checked g arrays in
 (if admitted then if valid then FlowCheckedValid else FlowCheckedInvalid else FlowCheckedAllocation,
 FlowCheckWork shape_work conversion_work scan_work)
 end else (FlowCheckedInvalid,FlowCheckWork shape_work flow_conversion_zero flow_scan_zero).
Definition flow_complete_check g w :=
 match fst(flow_complete_check_work g w)with FlowCheckedValid=>true|_=>false end.
Theorem flow_complete_result_reference g w :
 fst(flow_complete_check_work g w)=
 if flow_indexed_input_shape g w then
 match flow_array_witness_of_list g w with
 |None=>FlowCheckedAllocation
 |Some arrays=>if flow_array_shape_ok g arrays(flow_array_initial(flow_vertices g)(flow_size g))
 then if check_flow_array g arrays then FlowCheckedValid else FlowCheckedInvalid
 else FlowCheckedAllocation end else FlowCheckedInvalid.
Proof.
 unfold flow_complete_check_work,flow_indexed_input_shape.
 destruct(flow_input_shape_work g w)as[shape ws];cbn [fst];destruct shape;[|reflexivity].
 unfold flow_array_witness_of_list.
 destruct(flow_array_witness_of_list_work g w)as[converted wc];cbn [fst];destruct converted;[|reflexivity].
 destruct(flow_scan_checked g f)as[[admitted valid]work]eqn:E;cbn [fst].
 pose proof(flow_scan_checked_refines g f)as H;rewrite E in H;cbn [fst] in H;inversion H;reflexivity.
Qed.
Theorem flow_complete_check_refines g w : flow_complete_check g w=check_flow_indexed g w.
Proof.
 unfold flow_complete_check;rewrite flow_complete_result_reference.
 unfold check_flow_indexed.
 destruct(flow_indexed_input_shape g w)eqn:Hs.
 - destruct(flow_array_witness_of_list g w)as[a|];[|reflexivity].
   destruct(flow_array_shape_ok g a(flow_array_initial(flow_vertices g)(flow_size g)))eqn:Ha.
   + destruct(check_flow_array g a);reflexivity.
   + unfold check_flow_array,check_flow_array_from_initial;rewrite Ha.
     now rewrite !andb_false_r.
 - rewrite flow_array_witness_of_list_reference,Hs;reflexivity.
Qed.
Lemma flow_conversion_success_shape g w a :
 fst(flow_array_witness_of_list_work g w)=Some a -> flow_indexed_input_shape g w=true.
Proof.
 change(flow_array_witness_of_list g w=Some a -> flow_indexed_input_shape g w=true).
 rewrite flow_array_witness_of_list_reference.
 destruct(flow_indexed_input_shape g w);[reflexivity|discriminate].
Qed.
Theorem flow_check_work_success g w :
 fst(flow_complete_check_work g w)=FlowCheckedValid ->
 flow_check_units(snd(flow_complete_check_work g w))=32*flow_size g+9*flow_vertices g+29.
Proof.
 unfold flow_complete_check_work.
 destruct(flow_input_shape_work g w)as[shape ws]eqn:Es;destruct shape;[|discriminate].
 destruct(flow_array_witness_of_list_work g w)as[[a|]wc]eqn:Ec;[|discriminate].
 destruct(flow_scan_checked g a)as[[admitted valid]sc]eqn:Et.
 destruct admitted,valid;try discriminate;intro H.
 pose proof(flow_conversion_units_success g w a)as Hc;rewrite Ec in Hc;cbn [fst snd] in Hc;specialize(Hc eq_refl).
 pose proof(flow_scan_units_exact g a)as Ht;rewrite Et in Ht;cbn [snd] in Ht.
 pose proof(flow_input_shape_work_exact g w)as Hs;rewrite Es in Hs;cbn [snd] in Hs.
 assert(Hshape:flow_indexed_input_shape g w=true)by(unfold flow_indexed_input_shape;rewrite Es;reflexivity).
 destruct(flow_indexed_shape_components g w Hshape)as[Hcols[Hx[Hp[Hl[Hu Hr]]]]].
 rewrite Hcols,Hx,Hp,Hl,Hu in Hs.
 unfold flow_check_units; cbn [snd flow_check_units check_pre_shape_nodes check_conversion check_scan];lia.
Qed.
Theorem flow_check_work_bound g w :
 flow_check_units(snd(flow_complete_check_work g w))<=
 5*flow_size g+12*flow_conversion_input_size w+29.
Proof.
 unfold flow_complete_check_work.
 destruct(flow_input_shape_work g w)as[shape ws]eqn:Es.
 pose proof(flow_input_shape_work_exact g w)as Hs;rewrite Es in Hs;cbn [snd] in Hs.
 destruct shape.
 - destruct(flow_array_witness_of_list_work g w)as[[a|]wc]eqn:Ec.
   + destruct(flow_scan_checked g a)as[[admitted valid]sc]eqn:Et.
     pose proof(flow_conversion_work_bound g w)as Hc;rewrite Ec in Hc;cbn [snd] in Hc.
     pose proof(flow_scan_units_exact g a)as Ht;rewrite Et in Ht;cbn [snd] in Ht.
     assert(Hshape:flow_indexed_input_shape g w=true)by(unfold flow_indexed_input_shape;rewrite Es;reflexivity).
     destruct(flow_indexed_shape_components g w Hshape)as[Hcols[Hx[Hp[Hl[Hu Hr]]]]].
     unfold flow_check_units; cbn [snd flow_check_units check_pre_shape_nodes check_conversion check_scan].
     unfold flow_conversion_input_size in *;lia.
   + pose proof(flow_conversion_work_bound g w)as Hc;rewrite Ec in Hc;cbn [snd] in Hc.
     unfold flow_check_units; cbn [snd flow_check_units check_pre_shape_nodes check_conversion check_scan flow_scan_units flow_scan_zero
      scan_edge_length_nodes scan_allocation_calls scan_initialization_slots scan_vertex_list_nodes scan_edge_steps scan_vertex_steps].
     unfold flow_scan_units,flow_scan_zero;cbn;unfold flow_conversion_input_size in *;lia.
 - unfold flow_check_units; cbn [snd flow_check_units check_pre_shape_nodes check_conversion check_scan flow_conversion_zero construction_zero
   flow_conversion_units flow_shape_nodes flow_column_map_nodes flow_array_construction construction_list_nodes construction_writes
   construction_requested_slots flow_scan_units flow_scan_zero scan_edge_length_nodes scan_allocation_calls scan_initialization_slots
   scan_vertex_list_nodes scan_edge_steps scan_vertex_steps].
   unfold flow_conversion_units,flow_conversion_zero,construction_zero,flow_scan_units,flow_scan_zero;cbn;unfold flow_conversion_input_size;lia.
Qed.
