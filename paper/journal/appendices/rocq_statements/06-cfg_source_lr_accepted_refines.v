Theorem cfg_source_lr_accepted_refines limits source model certificate bound :
 cfg_source_lr_diagnostic_bytes limits source model certificate=LRAccepted bound ->
 exists input theta rho packet,
 cfg_source_lr_decode_inputs source model=NumericInputDecoded(input,(theta,rho)) /\
 cfg_lr_decode_packet certificate=NumericInputDecoded packet /\
 cfg_source_input_meaning source input /\
 cfg_source_packet_bound input model packet=true /\
 cfg_lr_check_finite input theta rho(cfg_packet_certificate packet)=Some bound.
