Theorem checked_flow_dual_upper_bound g w x :
  flow_graph_ok g = true -> flow_dual_ok g w = true -> flow_feasible g x ->
  flow_objective g x <= flow_dual_objective g w.
