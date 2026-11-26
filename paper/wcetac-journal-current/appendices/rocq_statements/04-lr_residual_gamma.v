Definition lr_residual_gamma theta rho origin residual service :=
 lr_service_clock service<=origin /\
 lr_service_envelope theta rho service<=origin+residual.
