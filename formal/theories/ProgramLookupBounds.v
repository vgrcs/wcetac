(* SPDX-License-Identifier: BSD-3-Clause
   The executable support check establishes bounded code-table height. The
   bound applies to arbitrary queries, including missing and malformed PCs. *)
From Stdlib Require Import List Bool ZArith Arith Lia FMapPositive.
From WcetProof Require Import IntegerLookup IntegerLookupWork IntegerLookupHeight
 RegisterIdentity CfgInputAdmission MemoryPipelineInput ModelPreparationWork
 CfgFiniteCertificate MemoryPipelineFinite.
Local Open Scope nat_scope.
Lemma supported_address_word32 address :
 (match occurrence_pc(Some(InstructionOccurrence 0 address)) with PcOperand _=>true|_=>false end)=true ->
 (-4294967295<=address<=4294967295)%Z.
Proof.
 destruct(occurrence_pc(Some(InstructionOccurrence 0 address)))eqn:H;[|discriminate].
 intros _;destruct(occurrence_pc_rule _ _ H) as [_ [Hr _]];cbn [occurrence_address] in Hr;lia.
Qed.
Lemma cfg_supported_code_addresses code : cfg_code_supported code=true ->
 Forall(fun binding=>(-4294967295<=fst binding<=4294967295)%Z)code.
Proof.
 intro H;apply Forall_forall;intros [address instruction] Hin.
 unfold cfg_code_supported in H;apply forallb_forall with (x:=(address,instruction)) in H;[|exact Hin].
 apply andb_true_iff in H as [_ H];cbn [fst] in *;apply supported_address_word32;exact H.
Qed.
Lemma memory_supported_code_addresses code : memory_code_supported code=true ->
 Forall(fun binding=>(-4294967295<=fst binding<=4294967295)%Z)code.
Proof.
 intro H;apply Forall_forall;intros [address instruction] Hin.
 unfold memory_code_supported in H;apply forallb_forall with (x:=(address,instruction)) in H;[|exact Hin].
 apply andb_true_iff in H as [_ H];cbn [fst] in *;apply supported_address_word32;exact H.
Qed.
Theorem cfg_supported_code_query_bound code query : cfg_code_supported code=true ->
 snd(integer_lookup_work(integer_table code)query)<=34.
Proof. intro H;apply integer_lookup_table_word32;apply cfg_supported_code_addresses;exact H. Qed.
Theorem memory_supported_code_query_bound code query : memory_code_supported code=true ->
 snd(integer_lookup_work(integer_table code)query)<=34.
Proof. intro H;apply integer_lookup_table_word32;apply memory_supported_code_addresses;exact H. Qed.
Lemma word32_binding_bits A (code:list(Z*A)) :
 Forall(fun binding=>(-4294967295<=fst binding<=4294967295)%Z)code ->
 integer_binding_bits code<=33*List.length code.
Proof.
 intro H;apply integer_binding_bits_uniform.
 eapply Forall_impl;[|exact H];intros binding Hb;apply integer_key_word32_width;exact Hb.
Qed.
Theorem cfg_supported_preparation_bound input : cfg_code_supported(cfg_input_code input)=true ->
 snd(cfg_problem_work input)<=35*List.length(cfg_input_code input)+3.
Proof.
 intro H;rewrite cfg_problem_work_exact;unfold cfg_problem_budget.
 pose proof(word32_binding_bits _ _ (cfg_supported_code_addresses _ H));lia.
Qed.
Theorem memory_supported_preparation_bound input : memory_code_supported(memory_input_code input)=true ->
 snd(memory_problem_work input)<=35*List.length(memory_input_code input)+
 List.length(snd(memory_input_region input))+5.
Proof.
 intro H;rewrite memory_problem_work_exact;unfold memory_problem_budget.
 pose proof(word32_binding_bits _ _ (memory_supported_code_addresses _ H));lia.
Qed.
Theorem cfg_supported_queries_bound code queries : cfg_code_supported code=true ->
 lookup_query_work(integer_table code)queries<=34*List.length queries.
Proof.
 intro H;apply lookup_query_work_width.
 eapply Forall_impl;[|apply cfg_supported_code_addresses;exact H].
 intros binding Hb;apply integer_key_word32_width;exact Hb.
Qed.
Theorem memory_supported_queries_bound code queries : memory_code_supported code=true ->
 lookup_query_work(integer_table code)queries<=34*List.length queries.
Proof.
 intro H;apply lookup_query_work_width.
 eapply Forall_impl;[|apply memory_supported_code_addresses;exact H].
 intros binding Hb;apply integer_key_word32_width;exact Hb.
Qed.
Print Assumptions cfg_supported_queries_bound.
Print Assumptions memory_supported_queries_bound.
Print Assumptions cfg_supported_preparation_bound.
Print Assumptions memory_supported_preparation_bound.
