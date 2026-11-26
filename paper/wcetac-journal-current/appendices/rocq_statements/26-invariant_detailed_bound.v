Theorem invariant_detailed_bound P A (ops:invariant_interface P A)p e :
 local_work_units(snd(invariant_detailed ops p e))<=
 3+5*annotation_count e+3*coverage_slots_for e(seq 0(annotation_count e)).
