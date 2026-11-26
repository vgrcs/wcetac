Theorem cfg_checked_reachability p evidence : cfg_local_check p evidence=true ->
 forall s,cfg_checked_reachable p s -> cfg_checked_covered evidence s.
