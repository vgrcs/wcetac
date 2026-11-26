Theorem cfg_checked_round_capacity program parameters model file entry zero signed unsigned delay
 exit initial rows sites terms offsets upper ranks cap before clock labels events after finish :
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) before ->
 cfg_running_trace program parameters delay before clock labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
