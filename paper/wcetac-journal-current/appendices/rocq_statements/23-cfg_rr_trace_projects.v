Theorem cfg_rr_trace_projects p units others target population beginning labels events state resource :
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_local_model p)=rr_qnat units ->
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events state resource ->
 exists finish,cfg_lr_observed_trace p (rr_machine_theta population) (rr_machine_rho population)
 beginning (lr_service_initial(rr_machine_theta population)) labels events state finish /\
 machine_rr_corresponds population resource finish.
