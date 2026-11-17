(* SPDX-License-Identifier: BSD-3-Clause
   LP witness record parser accounting. This validates transport structure,
   not LP feasibility. Arithmetic bit costs and invariant accounting separate. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition WireScalarWork
 CollectingCertificateWire Flow.
Local Open Scope nat_scope.
Definition read_flow_witness_work :=
 pbind_work (read_list_work read_nat_work) (fun columns =>
 pbind_work (read_list_work read_q_work) (fun primal =>
 pbind_work (read_list_work read_q_work) (fun potential =>
 pbind_work (read_list_work read_q_work) (fun lower =>
 pbind_work (read_list_work read_q_work) (fun upper =>
 pbind_work read_q_work (fun claimed =>
 preturn_work (FlowWitness columns primal potential lower upper claimed))))))).
Theorem read_flow_witness_work_reference input :
 fst (read_flow_witness_work input) = collecting_read_flow_witness input.
Proof.
 unfold read_flow_witness_work,collecting_read_flow_witness,collecting_read_list.
 apply pbind_work_reference.
 - intros; apply read_list_work_reference; apply read_nat_work_reference.
 - intros columns tokens; apply pbind_work_reference.
   + intros; apply read_list_work_reference; apply read_q_work_reference.
   + intros primal tokens'; apply pbind_work_reference.
     * intros; apply read_list_work_reference; apply read_q_work_reference.
     * intros potential tokens''; apply pbind_work_reference.
       -- intros; apply read_list_work_reference; apply read_q_work_reference.
       -- intros lower tokens'''; apply pbind_work_reference.
          ++ intros; apply read_list_work_reference; apply read_q_work_reference.
          ++ intros upper tokens''''; apply pbind_work_reference.
             ** apply read_q_work_reference.
             ** intros; apply preturn_work_reference.
Qed.
Theorem read_flow_witness_work_contract input :
 parser_work_contract 4 28 input (read_flow_witness_work input).
Proof.
 unfold read_flow_witness_work.
 apply (pbind_work_contract _ _ _ _ 4 4 23); [apply read_nat_list_contract|].
 intros columns tokens.
 apply (pbind_work_contract _ _ _ _ 4 4 18); [apply read_q_list_contract|].
 intros primal tokens'.
 apply (pbind_work_contract _ _ _ _ 4 4 13); [apply read_q_list_contract|].
 intros potential tokens''.
 apply (pbind_work_contract _ _ _ _ 4 4 8); [apply read_q_list_contract|].
 intros lower tokens'''.
 apply (pbind_work_contract _ _ _ _ 4 4 3); [apply read_q_list_contract|].
 intros upper tokens''''.
 apply (pbind_work_contract _ _ _ _ 4 1 1).
 - eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia.
   apply read_q_work_contract.
 - intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia.
   apply preturn_work_contract.
Qed.
Theorem read_flow_witness_work_bound input :
 snd (read_flow_witness_work input) <= 4 * List.length input + 28.
Proof.
 pose proof (read_flow_witness_work_contract input) as H.
 destruct (read_flow_witness_work input) as [[[value rest]|] work];
 unfold parser_work_contract in H; cbn [snd fst] in *; nia.
Qed.
Print Assumptions read_flow_witness_work_reference.
Print Assumptions read_flow_witness_work_contract.
Print Assumptions read_flow_witness_work_bound.

Definition read_flow_edge_work :=
 pbind_work read_nat_work (fun source =>
 pbind_work read_nat_work (fun target =>
 pbind_work read_z_work (fun capacity =>
 pbind_work read_z_work (fun cost =>
 preturn_work (FlowEdge source target capacity cost))))).
Theorem read_flow_edge_work_reference input :
 fst (read_flow_edge_work input) = read_flow_edge input.
Proof.
 unfold read_flow_edge_work,read_flow_edge.
 apply pbind_work_reference; [apply read_nat_work_reference|].
 intros source tokens; apply pbind_work_reference; [apply read_nat_work_reference|].
 intros target tokens'; apply pbind_work_reference; [apply read_z_work_reference|].
 intros capacity tokens''; apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem read_flow_edge_work_contract input :
 parser_work_contract 1 9 input (read_flow_edge_work input).
Proof.
 unfold read_flow_edge_work.
 apply (pbind_work_contract _ _ _ _ 1 1 7); [apply read_nat_work_contract|].
 intros source tokens.
 apply (pbind_work_contract _ _ _ _ 1 1 5); [apply read_nat_work_contract|].
 intros target tokens'.
 apply (pbind_work_contract _ _ _ _ 1 1 3); [apply read_z_work_contract|].
 intros capacity tokens''.
 apply (pbind_work_contract _ _ _ _ 1 1 1); [apply read_z_work_contract|].
 intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia.
 apply preturn_work_contract.
Qed.
Theorem read_flow_edge_work_consumes : parser_consumes read_flow_edge_work.
Proof.
 intros input value rest H; rewrite read_flow_edge_work_reference in H.
 unfold read_flow_edge,read_nat,pbind,read_z,preturn in H.
 destruct input as [|source tokens]; [discriminate|].
 destruct (BinInt.Z.leb BinNums.Z0 source); [|discriminate].
 destruct tokens as [|target tokens]; [discriminate|].
 destruct (BinInt.Z.leb BinNums.Z0 target); [|discriminate].
 destruct tokens as [|capacity tokens]; [discriminate|].
 destruct tokens as [|cost tokens]; [discriminate|].
 inversion H; subst; simpl; lia.
Qed.
Definition read_flow_graph_work :=
 pbind_work read_nat_work (fun vertices =>
 pbind_work read_nat_work (fun entry =>
 pbind_work read_nat_work (fun exit =>
 pbind_work (read_list_work read_flow_edge_work) (fun edges =>
 preturn_work (FlowGraph vertices entry exit edges))))).
Theorem read_flow_graph_work_reference input :
 fst (read_flow_graph_work input) = collecting_read_flow_graph input.
Proof.
 unfold read_flow_graph_work,collecting_read_flow_graph,collecting_read_list.
 apply pbind_work_reference; [apply read_nat_work_reference|].
 intros vertices tokens; apply pbind_work_reference; [apply read_nat_work_reference|].
 intros entry tokens'; apply pbind_work_reference; [apply read_nat_work_reference|].
 intros exit tokens''; apply pbind_work_reference.
 - intros; apply read_list_work_reference; apply read_flow_edge_work_reference.
 - intros; apply preturn_work_reference.
Qed.
Theorem read_flow_graph_work_contract input :
 parser_work_contract 12 20 input (read_flow_graph_work input).
Proof.
 unfold read_flow_graph_work.
 apply (pbind_work_contract _ _ _ _ 12 1 18).
 - eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract.
 - intros vertices tokens. apply (pbind_work_contract _ _ _ _ 12 1 16).
   + eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract.
   + intros entry tokens'. apply (pbind_work_contract _ _ _ _ 12 1 14).
     * eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract.
     * intros exit tokens''. apply (pbind_work_contract _ _ _ _ 12 12 1).
       -- change (parser_work_contract (1+9+2) (9+3) tokens'' (read_list_work read_flow_edge_work tokens'')).
          apply read_list_consumed_contract; [apply read_flow_edge_work_contract|apply read_flow_edge_work_consumes].
       -- intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem read_flow_graph_work_bound input :
 snd (read_flow_graph_work input) <= 12 * List.length input + 20.
Proof.
 pose proof (read_flow_graph_work_contract input) as H.
 destruct (read_flow_graph_work input) as [[[value rest]|] work];
 unfold parser_work_contract in H; cbn [snd fst] in *; nia.
Qed.
Print Assumptions read_flow_edge_work_reference.
Print Assumptions read_flow_edge_work_contract.
Print Assumptions read_flow_edge_work_consumes.
Print Assumptions read_flow_graph_work_reference.
Print Assumptions read_flow_graph_work_contract.
Print Assumptions read_flow_graph_work_bound.
