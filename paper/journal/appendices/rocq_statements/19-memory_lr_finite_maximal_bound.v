Theorem memory_lr_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned memory
 delivered departure labels events after finish :
 let beginning:=memory_finite_initial input file actualSigned actualUnsigned memory in
 memory_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 machine_path_resource (MemoryPipelineRound.memory_pipeline_prepare (memory_finite_program input) (memory_finite_model input))
 theta rho (fst beginning) (snd beginning) (round_core_model_request_size(memory_finite_model input)) delivered departure ->
 memory_lr_observed_trace (memory_lr_finite_problem input) theta rho beginning (lr_service_initial theta) labels events after finish ->
 memory_lr_finite_maximal (memory_lr_finite_problem input) theta rho after finish ->
 memory_finished_at (memory_finite_program input) after /\ lr_service_clock finish<=bound.
