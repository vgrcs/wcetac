Theorem cfg_rr_finite_exists_and_bounded input units others target population certificate bound
 file actualSigned actualUnsigned :
 let beginning := cfg_finite_initial input file actualSigned actualUnsigned in
 cfg_lr_check_finite input (rr_machine_theta population) (rr_machine_rho population) certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning
   (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_finite_model input)=rr_qnat units ->
 exists labels events after finish,
 cfg_rr_trace (cfg_finite_problem input) units others target beginning
   (rr_machine_initial population) labels events after finish /\
 cfg_rr_finite_maximal (cfg_finite_problem input) units others target after finish /\
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\
 rr_qnat (rr_machine_now finish)<=bound.
