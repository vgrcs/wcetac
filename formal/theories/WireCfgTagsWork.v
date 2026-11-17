(* SPDX-License-Identifier: BSD-3-Clause
   Current CFG wire tags. Cost units count token inspection and classifier
   invocation; classifier arithmetic costs are separate. No invariant checks. *)
From Stdlib Require Import List ZArith Bool Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 CfgCertificateWire CollectingCertificateWire.
Import ListNotations.
Local Open Scope nat_scope.
Definition read_tag_work {A} (classify:Z->option A) : work_parser A := fun input =>
 match input with
 | [] => (None,1)
 | tag::rest => (option_map (fun value => (value,rest)) (classify tag),2)
 end.
Lemma read_tag_work_contract A (classify:Z->option A) input :
 parser_work_contract 1 1 input (read_tag_work classify input).
Proof.
 destruct input as [|tag rest]; unfold read_tag_work,parser_work_contract; cbn [fst snd].
 - simpl; lia.
 - destruct (classify tag); cbn [option_map fst snd List.length]; intuition lia.
Qed.
Lemma read_tag_work_consumes A (classify:Z->option A) : parser_consumes (read_tag_work classify).
Proof.
 intros input value rest H; destruct input as [|tag tail]; [discriminate|].
 unfold read_tag_work in H; destruct (classify tag); inversion H; subst; cbn [List.length]; lia.
Qed.
Definition cfg_bool_classify (tag:Z) := match tag with
 | 0%Z=>Some false | 1%Z=>Some true | _=>None end.
Definition cfg_flag_classify (tag:Z) := match tag with
 | (-1)%Z=>Some None | 0%Z=>Some(Some false) | 1%Z=>Some(Some true) | _=>None end.
Definition cfg_reference_classify (tag:Z) :=
 if Z.eqb tag (-1) then Some None
 else if Z.leb 0 tag then Some(Some(Z.to_nat tag)) else None.
Definition cfg_read_bool_work := read_tag_work cfg_bool_classify.
Definition cfg_read_flag_work := read_tag_work cfg_flag_classify.
Definition cfg_read_reference_work := read_tag_work cfg_reference_classify.
Theorem cfg_read_bool_work_reference input :
 fst (cfg_read_bool_work input) = cfg_read_bool input.
Proof.
 destruct input as [|tag rest]; [reflexivity|].
 unfold cfg_read_bool_work,read_tag_work,cfg_bool_classify,cfg_read_bool,pbind,read_z.
 destruct tag as [|p|p]; [reflexivity|destruct p|]; reflexivity.
Qed.
Theorem cfg_read_flag_work_reference input :
 fst (cfg_read_flag_work input) = cfg_read_flag input.
Proof.
 destruct input as [|tag rest]; [reflexivity|].
 unfold cfg_read_flag_work,read_tag_work,cfg_flag_classify,cfg_read_flag,pbind,read_z.
 destruct tag as [|p|p]; [reflexivity|destruct p|destruct p]; reflexivity.
Qed.
Theorem cfg_read_reference_work_reference input :
 fst (cfg_read_reference_work input) = collecting_read_option_nat input.
Proof.
 destruct input as [|tag rest]; [reflexivity|].
 unfold cfg_read_reference_work,read_tag_work,cfg_reference_classify,collecting_read_option_nat,pbind,read_z.
 destruct (Z.eqb tag (-1)); [reflexivity|]. destruct (Z.leb 0 tag); reflexivity.
Qed.
Lemma cfg_reference_list_contract input :
 parser_work_contract 4 4 input (read_list_work cfg_read_reference_work input).
Proof.
 change (parser_work_contract (1+1+2) (1+3) input (read_list_work cfg_read_reference_work input)).
 apply read_list_consumed_contract; [apply read_tag_work_contract|apply read_tag_work_consumes].
Qed.
Definition cfg_read_coverage_work := read_list_work (read_list_work cfg_read_reference_work).
Theorem cfg_read_coverage_work_reference input :
 fst (cfg_read_coverage_work input) =
 collecting_read_list (collecting_read_list collecting_read_option_nat) input.
Proof.
 unfold cfg_read_coverage_work,collecting_read_list.
 apply read_list_work_reference; intro tokens.
 apply read_list_work_reference; apply cfg_read_reference_work_reference.
Qed.
Theorem cfg_read_coverage_work_contract input :
 parser_work_contract 10 7 input (cfg_read_coverage_work input).
Proof.
 change (parser_work_contract (4+4+2) (4+3) input (read_list_work (read_list_work cfg_read_reference_work) input)).
 apply read_list_consumed_contract; [apply cfg_reference_list_contract|].
 apply read_list_work_consumes; apply read_tag_work_consumes.
Qed.
Print Assumptions cfg_read_bool_work_reference.
Print Assumptions cfg_read_flag_work_reference.
Print Assumptions cfg_read_reference_work_reference.
Print Assumptions cfg_read_coverage_work_reference.
Print Assumptions cfg_read_coverage_work_contract.
