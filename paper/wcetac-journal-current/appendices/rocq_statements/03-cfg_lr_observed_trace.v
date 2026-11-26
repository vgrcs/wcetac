Definition cfg_lr_observed_trace p :=
 machine_lr_observed_trace (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state:order_state=>cfg_local_program p (order_pc state)<>None).
