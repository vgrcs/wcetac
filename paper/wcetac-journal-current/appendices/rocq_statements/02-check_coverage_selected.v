Lemma check_coverage_selected {A} included (e : invariant_evidence A)
    outputs refs output :
  check_coverage included e outputs refs = true ->
  In (Some output) outputs ->
  exists reference upper,
    bounded_annotation e reference = Some upper /\ included output upper = true.
