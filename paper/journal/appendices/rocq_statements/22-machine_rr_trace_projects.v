Theorem machine_rr_trace_projects population beginning initial labels events state resource :
 (0<units)%nat -> NoDup population -> In target population ->
 (forall state core next prepared,prepare state core=RoundCoreSuccess(next,prepared) -> machine_rr_size units prepared) ->
 machine_rr_trace beginning initial labels events state resource ->
 forall service,machine_rr_corresponds population initial service ->
 exists finish,
 machine_lr_observed_trace prepare present (rr_machine_theta population) (rr_machine_rho population)
 beginning service labels events state finish /\ machine_rr_corresponds population resource finish.
