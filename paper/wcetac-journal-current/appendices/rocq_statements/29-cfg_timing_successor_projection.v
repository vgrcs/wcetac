Theorem cfg_timing_successor_projection p a :
 option_map (map (fun output=>Some (fst output))) (cfg_local_timing_successors p a)=cfg_local_successors p a.
