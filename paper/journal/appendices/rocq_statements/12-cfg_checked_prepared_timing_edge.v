Theorem cfg_checked_prepared_timing_edge p evidence source a state core next prepared :
 cfg_local_check p evidence=true -> bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a (state,core) ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists target upper,
 cfg_timing_edge p evidence source target (machine_local_prepared_label prepared) /\
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper (next,machine_round_prepared_after prepared).
