Theorem cfg_lr_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned
 delivered departure labels events after finish :
 let beginning:=cfg_finite_initial input file actualSigned actualUnsigned in
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 machine_path_resource (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 theta rho (fst beginning) (snd beginning) (round_core_model_request_size(cfg_finite_model input)) delivered departure ->
 cfg_lr_observed_trace (cfg_finite_problem input) theta rho beginning (lr_service_initial theta) labels events after finish ->
 cfg_lr_finite_maximal (cfg_finite_problem input) theta rho after finish ->
 cfg_finished_at (order_code_image(cfg_input_code input)) (cfg_input_exit input) after /\ lr_service_clock finish<=bound.
