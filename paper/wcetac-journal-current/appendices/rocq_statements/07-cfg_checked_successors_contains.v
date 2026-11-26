Theorem cfg_checked_successors_contains p a outputs s t :
 cfg_local_successors p a = Some outputs -> cfg_normalized_gamma a s -> cfg_checked_step p tt s t ->
 exists output, In (Some output) outputs /\ cfg_normalized_gamma output t.
