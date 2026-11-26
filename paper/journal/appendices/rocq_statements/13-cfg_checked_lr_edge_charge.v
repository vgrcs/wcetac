Theorem cfg_checked_lr_edge_charge p evidence theta rho g project dimensions source a
 state core next prepared service finish origin :
 0<=theta -> 0<rho ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p)))
 g project dimensions=true ->
 bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a (state,core) ->
 cfg_concrete_terminal p (state,core)=false ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess(next,prepared) ->
 lr_residual_gamma theta rho origin 0 service ->
 lr_service_step theta rho (machine_service_event prepared) service finish ->
 exists target upper dimension,
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper (next,machine_round_prepared_after prepared) /\
 (dimension<flow_size g)%nat /\
 flow_source (flow_edge_at g dimension)=project source /\
 flow_target (flow_edge_at g dimension)=project target /\
 lr_residual_gamma theta rho (origin+inject_Z(flow_cost(flow_edge_at g dimension))) 0 finish.
