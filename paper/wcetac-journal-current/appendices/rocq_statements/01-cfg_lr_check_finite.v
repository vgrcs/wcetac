Definition cfg_lr_check_finite input theta rho certificate : option Q :=
 if fst(cfg_finite_shape_work (cfg_lr_shape_input input) certificate) then
 match (fst(cfg_finite_arrays_work certificate)),
 (fst(finite_table_build_work (cfg_certificate_projection certificate))),
 (fst(finite_table_build_work (cfg_certificate_dimensions certificate))) with
 |Some arrays,Some project,Some dimensions=>
 if cfg_lr_finite_check_with input theta rho certificate (invariant_array_evidence arrays)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions)
 then Some(flow_claimed (cfg_certificate_lp certificate)) else None
 |_,_,_=>None end else None.
