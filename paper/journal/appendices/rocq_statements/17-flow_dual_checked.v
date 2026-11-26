Lemma flow_dual_checked g w i : flow_dual_ok g w = true -> (i < flow_size g)%nat ->
  0 <= flow_l w i /\ 0 <= flow_u w i /\
  flow_p w (flow_source (flow_edge_at g i)) - flow_p w (flow_target (flow_edge_at g i)) -
    flow_l w i + flow_u w i == inject_Z (flow_cost (flow_edge_at g i)).
