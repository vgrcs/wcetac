(* SPDX-License-Identifier: BSD-3-Clause
   Explicit executable preparation of code tables and address lists. Initial
   domain interpretation and scalar model construction retain callback costs. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import IntegerLookup ArrayConstructionWork AssemblyOrderImage
 CfgFiniteCertificate CfgInputAdmission CfgLocalClosure MemoryPipelineFinite
 MemoryPipelineInput MemoryPipelineClosure MemoryPipelineDiagnostic AssemblyMemoryCFG.
Definition cfg_problem_work input :=
 let code:=integer_table_with_work(cfg_input_code input) in
 let addresses:=construction_map fst (cfg_input_code input) in
 let region:=cfg_input_region input in
 (CfgLocalProblem (fun pc=>integer_lookup(fst code)pc)(cfg_finite_model input)
 (fst addresses)(cfg_input_exit input)
 (cfg_input_annotation(cfg_value_registers region)(cfg_value_pc region)(cfg_value_zero region)
 (cfg_value_signed region)(cfg_value_unsigned region)),snd code+snd addresses+1).
Theorem cfg_problem_work_reference input : fst(cfg_problem_work input)=cfg_finite_problem input.
Proof.
 unfold cfg_problem_work,cfg_finite_problem,cfg_input_problem,order_code_image.
 rewrite construction_map_exact;reflexivity.
Qed.
Definition cfg_problem_budget input :=
 2*List.length(cfg_input_code input)+integer_binding_bits(cfg_input_code input)+3.
Theorem cfg_problem_work_exact input : snd(cfg_problem_work input)=cfg_problem_budget input.
Proof. unfold cfg_problem_work,cfg_problem_budget;rewrite construction_map_exact;cbn [snd];rewrite integer_table_work_exact;lia. Qed.
Definition memory_problem_work input :=
 let code:=integer_table_with_work(memory_input_code input) in
 let addresses:=construction_map fst (memory_input_code input) in
 let cells:=snd(memory_input_region input) in
 let size:=construction_length cells in
 let region:=fst(memory_input_region input) in
 let initial:=memory_input_value(cfg_value_registers region)(cfg_value_pc region)(cfg_value_zero region)
 (cfg_value_signed region)(cfg_value_unsigned region) cells in
 let program:=MemoryCfgProblem(fun pc=>integer_lookup(fst code)pc)(memory_input_exit input)
 (fst size)(memory_input_address_budget input) initial in
 (MemoryLocalProblem program (memory_finite_model input)(fst addresses)(memory_input_exit input)
 (memory_input_annotation(cfg_value_registers region)(cfg_value_pc region)(cfg_value_zero region)
 (cfg_value_signed region)(cfg_value_unsigned region)cells),snd code+snd addresses+snd size+2).
Theorem memory_problem_work_reference input : fst(memory_problem_work input)=memory_diagnostic_problem input.
Proof.
 unfold memory_problem_work,memory_diagnostic_problem,memory_input_problem,memory_input_program,memory_code_image.
 rewrite construction_map_exact,construction_length_exact;reflexivity.
Qed.
Definition memory_problem_budget input :=
 2*List.length(memory_input_code input)+integer_binding_bits(memory_input_code input)+
 List.length(snd(memory_input_region input))+5.
Theorem memory_problem_work_exact input : snd(memory_problem_work input)=memory_problem_budget input.
Proof.
 unfold memory_problem_work,memory_problem_budget;rewrite construction_map_exact,construction_length_exact;
 cbn [snd];rewrite integer_table_work_exact;lia.
Qed.
Print Assumptions cfg_problem_work_reference.
Print Assumptions memory_problem_work_reference.
