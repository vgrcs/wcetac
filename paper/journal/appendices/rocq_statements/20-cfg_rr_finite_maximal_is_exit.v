Theorem cfg_rr_finite_maximal_is_exit p units others target population model file entry zero signed unsigned
 initial rows labels events state resource :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_local_model p)=rr_qnat units ->
 cfg_supported_source_image (cfg_local_program p) ->
 order_check (cfg_local_program p) (cfg_local_exit p) initial rows=true ->
 order_gamma initial (fst beginning) ->
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events state resource ->
 cfg_rr_finite_maximal p units others target state resource ->
 cfg_finished_at (cfg_local_program p) (cfg_local_exit p) state.
