Theorem cfg_resource_finite_exists_and_bounded input theta rho certificate bound
 file actualSigned actualUnsigned delivered departure :
 let beginning := cfg_finite_initial input file actualSigned actualUnsigned in
 0<=theta -> 0<rho ->
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning
   (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 machine_coherent_resource
   (CfgRound.cfg_prepare (order_code_image (cfg_input_code input)) (cfg_finite_model input))
   theta rho departure (fst beginning) (snd beginning)
   (round_core_model_request_size (cfg_finite_model input)) delivered ->
 exists labels events after finish,
 cfg_resource_trace (cfg_finite_problem input) rho departure beginning
   (lr_service_initial theta) labels events after finish /\
 cfg_resource_maximal (cfg_finite_problem input) rho departure after finish /\
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\
 lr_service_clock finish<=bound.
