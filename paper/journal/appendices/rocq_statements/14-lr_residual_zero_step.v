Theorem lr_residual_zero_step theta rho origin event before after :
 0<=theta -> 0<rho ->
 lr_residual_gamma theta rho origin 0 before ->
 lr_service_step theta rho event before after ->
 lr_residual_gamma theta rho (origin+lr_residual_charge theta rho 0 event) 0 after.
