(* SPDX-License-Identifier: BSD-3-Clause
   Exact accepted LP conversion counts, before the sparse feasibility scan. *)
From Stdlib Require Import List Arith Bool Lia QArith.
From WcetProof Require Import Flow FlowArray ArrayConstructionWork FlowShapeWork.
Local Open Scope nat_scope.
Ltac conversion_success_work equation :=
 match type of equation with
 | @count_array_of_list_work ?A ?d ?xs = (Some ?a,?work) =>
   let H:=fresh "Hwork" in
   pose proof(count_array_of_list_work_success A d xs a)as H;
   rewrite equation in H; cbn [fst snd] in H; specialize(H eq_refl)
 end.
Theorem flow_conversion_work_success g w array :
 fst(flow_array_witness_of_list_work g w)=Some array ->
 snd(flow_array_witness_of_list_work g w)=
 FlowConversionWork (6*flow_size g+flow_vertices g+7) (flow_size g+1)
 (ArrayConstructionWork (8*flow_size g+2*flow_vertices g+10)
 (4*flow_size g+flow_vertices g) (4*flow_size g+flow_vertices g)).
Proof.
 unfold flow_array_witness_of_list_work.
 destruct(flow_input_shape_work g w)as[shape shape_work]eqn:Hs.
 destruct shape;[|discriminate].
 assert(Hshape:flow_indexed_input_shape g w=true)by(unfold flow_indexed_input_shape;rewrite Hs;reflexivity).
 pose proof(flow_input_shape_work_exact g w)as Hsw;rewrite Hs in Hsw;cbn [snd] in Hsw.
 destruct(flow_indexed_shape_components g w Hshape)as[Hc[Hx[Hp[Hl[Hu Hrange]]]]].
 rewrite Hc,Hx,Hp,Hl,Hu in Hsw.
 rewrite construction_map_exact.
 destruct(count_array_of_list_work (flow_array_index 0)(map flow_array_index(flow_columns w)))as[c wc]eqn:Ec.
 destruct(count_array_of_list_work 0%Q(flow_primal w))as[x wx]eqn:Ex.
 destruct(count_array_of_list_work 0%Q(flow_potential w))as[p wp]eqn:Ep.
 destruct(count_array_of_list_work 0%Q(flow_lower w))as[l wl]eqn:El.
 destruct(count_array_of_list_work 0%Q(flow_upper w))as[u wu]eqn:Eu.
 destruct c,x,p,l,u;cbn [fst];try discriminate;intro H.
 conversion_success_work Ec;conversion_success_work Ex;conversion_success_work Ep;
 conversion_success_work El;conversion_success_work Eu.
 cbn [snd].
 repeat match goal with H: _ = ArrayConstructionWork _ _ _ |- _ => rewrite H end.
 rewrite length_map,Hc,Hx,Hp,Hl,Hu.
 unfold construction_add;cbn [construction_list_nodes construction_writes construction_requested_slots].
 f_equal;[lia|lia|];f_equal;lia.
Qed.
Definition flow_conversion_input_size w :=
 List.length(flow_columns w)+List.length(flow_primal w)+List.length(flow_potential w)+
 List.length(flow_lower w)+List.length(flow_upper w).
Definition flow_conversion_units work := flow_shape_nodes work+flow_column_map_nodes work+
 construction_list_nodes(flow_array_construction work)+construction_writes(flow_array_construction work)+
 construction_requested_slots(flow_array_construction work).
Ltac conversion_work_bounds equation :=
 match type of equation with
 | @count_array_of_list_work ?A ?d ?xs = (_,?work) =>
   let H:=fresh "Hbounds" in pose proof(count_array_of_list_work_bounds A d xs)as H;
   rewrite equation in H;cbn [snd] in H;
   destruct H as[? [? ?]]
 end.
Theorem flow_conversion_work_bound g w :
 flow_conversion_units(snd(flow_array_witness_of_list_work g w))<=
 flow_size g+7*flow_conversion_input_size w+18.
Proof.
 unfold flow_array_witness_of_list_work.
 destruct(flow_input_shape_work g w)as[shape shape_work]eqn:Hs.
 pose proof(flow_input_shape_work_exact g w)as Hsw;rewrite Hs in Hsw;cbn [snd] in Hsw.
 destruct shape.
 - rewrite construction_map_exact.
   destruct(count_array_of_list_work (flow_array_index 0)(map flow_array_index(flow_columns w)))as[c wc]eqn:Ec.
   destruct(count_array_of_list_work 0%Q(flow_primal w))as[x wx]eqn:Ex.
   destruct(count_array_of_list_work 0%Q(flow_potential w))as[p wp]eqn:Ep.
   destruct(count_array_of_list_work 0%Q(flow_lower w))as[l wl]eqn:El.
   destruct(count_array_of_list_work 0%Q(flow_upper w))as[u wu]eqn:Eu.
   conversion_work_bounds Ec;conversion_work_bounds Ex;conversion_work_bounds Ep;
   conversion_work_bounds El;conversion_work_bounds Eu.
   unfold flow_conversion_units,flow_conversion_input_size,construction_add.
   cbn [snd flow_shape_nodes flow_column_map_nodes flow_array_construction
   construction_list_nodes construction_writes construction_requested_slots].
   rewrite length_map in *;lia.
 - unfold flow_conversion_units,flow_conversion_input_size,construction_zero.
   cbn [snd flow_shape_nodes flow_column_map_nodes flow_array_construction
   construction_list_nodes construction_writes construction_requested_slots];lia.
Qed.
Corollary flow_conversion_units_success g w array :
 fst(flow_array_witness_of_list_work g w)=Some array ->
 flow_conversion_units(snd(flow_array_witness_of_list_work g w))=
 23*flow_size g+5*flow_vertices g+18.
Proof.
 intro H;rewrite(flow_conversion_work_success g w array H).
 unfold flow_conversion_units;cbn;lia.
Qed.
