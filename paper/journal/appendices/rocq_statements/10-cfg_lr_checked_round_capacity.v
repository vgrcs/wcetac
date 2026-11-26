Theorem cfg_lr_checked_round_capacity p theta rho model file entry zero signed unsigned
 initial rows sites terms offsets upper ranks cap before service labels events after finish :
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 clos_refl_trans _ (cfg_successful_step (cfg_local_program p) (cfg_local_model p))
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_lr_observed_trace p theta rho before service labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
