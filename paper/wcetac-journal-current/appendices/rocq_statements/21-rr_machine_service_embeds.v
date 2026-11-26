Theorem rr_machine_service_embeds units others target population requested state after service :
 (0<units)%nat -> NoDup population -> In target population ->
 Permutation population (rr_machine_order state) ->
 lr_service_clock service==rr_qnat(rr_machine_now state) ->
 rr_qnat(rr_machine_last state)<=lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) service ->
 lr_service_work_nonnegative service ->
 rr_machine_service units others target requested state after ->
 exists following,
 lr_service_step (rr_machine_theta population) (rr_machine_rho population)
 (if requested then LRServiceRequest(rr_qnat units) else LRServiceIdle) service following /\
 lr_service_clock following==rr_qnat(rr_machine_now after) /\
 rr_qnat(rr_machine_last after)<=lr_service_envelope (rr_machine_theta population) (rr_machine_rho population) following /\
 lr_service_work_nonnegative following /\ Permutation population (rr_machine_order after).
