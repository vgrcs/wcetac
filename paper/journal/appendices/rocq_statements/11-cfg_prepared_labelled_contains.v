Lemma cfg_prepared_labelled_contains p a outputs state core next prepared :
 cfg_normalized_gamma a (state,core) ->
 cfg_local_timing_successors p a=Some outputs ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 exists output,In output outputs /\
 cfg_normalized_gamma (fst output) (next,machine_round_prepared_after prepared) /\
 snd output=machine_local_prepared_label prepared.
