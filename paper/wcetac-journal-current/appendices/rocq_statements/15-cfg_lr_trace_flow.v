Theorem cfg_lr_trace_flow p evidence theta rho g project dimensions before service labels observations after finish :
 0<=theta -> 0<rho ->
 cfg_local_check p evidence=true ->
 cfg_flow_binding_ok p evidence
 (lr_label_delay theta rho (round_core_model_request_size (cfg_local_model p))) g project dimensions=true ->
 cfg_lr_observed_trace p theta rho before service labels observations after finish ->
 forall source a counts charge,
 bounded_annotation evidence source=Some a ->
 cfg_normalized_gamma a before ->
 flow_prefix g (project source) counts charge ->
 lr_residual_gamma theta rho charge 0 service ->
 exists target upper finalCounts finalCharge,
 bounded_annotation evidence target=Some upper /\
 cfg_normalized_gamma upper after /\
 flow_prefix g (project target) finalCounts finalCharge /\
 lr_residual_gamma theta rho finalCharge 0 finish /\
 (forall i,finalCounts i<=counts i+inject_Z(Z.of_nat(length labels))).
