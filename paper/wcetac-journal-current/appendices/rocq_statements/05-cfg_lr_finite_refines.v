Theorem cfg_lr_finite_refines input theta rho certificate bound :
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 exists evidence project dimensions,
 cfg_lr_finite_check_with input theta rho certificate evidence project dimensions=true /\
 bound=flow_claimed(cfg_certificate_lp certificate).
