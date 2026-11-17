#!/usr/bin/env python3
"""Extract indexed timing coverage and check counted visits."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-timing-work-') as directory:
        out = Path(directory)
        (out/'Extract.v').write_text('''
From Stdlib Require Import ZArith Extraction ExtrOcamlBasic ExtrOcamlNatBigInt
 ExtrOcamlZBigInt ExtrOCamlInt63 ExtrOCamlPArray.
From WcetProof Require Import TimingDetailedWork TimingOperationWork TimingRowsWork TimingInstanceWork LabelledFlowWork LabelledFlowArray MemoryFlowArrayBinding MemoryPipelineBoundTests MemoryPipelineInvariantTests MemoryPipelineFlowBinding.
Extraction Language OCaml.
Extract Constant PrimArray.array "'a" => "'a Parray.t".
Extraction NoInline PrimArray.array.
Extract Constant Z.of_nat => "(fun n -> n)".
Extract Constant Z.to_nat => "(fun z -> Big_int_Z.max_big_int Big_int_Z.zero_big_int z)".
Extraction "flow_work.ml" labelled_flow_edges labelled_flow_outputs_work labelled_flow_array_outputs_ok
 memory_flow_binding_indexed_ok memory_flow_binding_ok memory_pipeline_test_problem memory_pipeline_test_evidence memory_bound_graph memory_bound_dims memory_timing_rows_work timing_outputs_detailed timing_rows_detailed timing_rows_work timing_operation_cost.
''')
        (out/'test.ml').write_text('''
open Flow_work
open Big_int_Z
let z = big_int_of_int
let q n = {qnum=z n;qden=unit_big_int}
let () =
 assert(memory_flow_binding_indexed_ok memory_pipeline_test_problem memory_pipeline_test_evidence (q 1) memory_bound_graph (fun n->n) memory_bound_dims);
 let rows_ok,rows_work=memory_timing_rows_work memory_pipeline_test_problem memory_pipeline_test_evidence (q 1)
   memory_bound_graph (Option.get(labelled_flow_edges memory_bound_graph)) (fun n->n) memory_bound_dims [z 0;z 1;z 2] in
 assert(rows_ok && eq_big_int rows_work (z 47));
 List.iter(fun n ->
   let graph={flow_vertices=z(n+1);flow_entry=z 0;flow_exit=z n;
     flow_edges=List.init n (fun i->{flow_source=z 0;flow_target=z(i+1);flow_capacity=z 1;flow_cost=z 1})} in
   let edges=Option.get(labelled_flow_edges graph) in
   let outputs=List.init n(fun _->((),q 1)) in
   let refs=List.init n(fun i->Some(z(i+1))) in
   let dims=List.init n z in
   let ok,work=labelled_flow_outputs_work (fun x->x) edges (fun x->x) (z 0) outputs refs dims in
   assert(ok && eq_big_int work (z(8*n+1)));
   let detailed,charges=timing_outputs_detailed(fun x->x)edges(fun x->x)(z 0)outputs refs dims in
   assert(detailed=(ok,work) && eq_big_int charges(z n));
   assert(ok=labelled_flow_array_outputs_ok (fun x->x) edges (fun x->x) (z 0) outputs refs dims);
   let ok,work=labelled_flow_outputs_work (fun x->x) edges (fun x->x) (z 0) outputs refs [z n] in
   assert(not ok && eq_big_int work (z 2))) [1;32;1024];
 let graph={flow_vertices=z 2;flow_entry=z 0;flow_exit=z 1;
 flow_edges=[{flow_source=z 0;flow_target=z 1;flow_capacity=z 1;flow_cost=z 1}]} in
 let edges=Option.get(labelled_flow_edges graph) in
 let evidence={annotation_count=z 2;entry_reference=z 0;
 annotation_at=(fun i->Some(int_of_big_int i));
 coverage_at=(fun i->Some(if eq_big_int i(z 0)then[Some(z 1)]else[]))} in
 let dims i=Some(if eq_big_int i(z 0)then[z 0]else[]) in
 let visited=ref [] in
 let successors a=visited:=a::!visited;Some(if a=0 then[1,{qnum=z 1;qden=z 2}]else[]) in
 let terminal a=a=1 in
 let result,detail=timing_rows_detailed successors terminal(fun q->q)evidence edges(fun x->x)(z 1)dims[z 0;z 1] in
 assert(fst result && List.rev !visited=[0;1]);
 assert(detail={timing_successors=z 2;timing_terminals=z 2;timing_charges=z 1});
 assert(result=timing_rows_work successors terminal(fun q->q)evidence edges(fun x->x)(z 1)dims[z 0;z 1]);
 assert(eq_big_int(timing_operation_cost {timing_successors=z 19;timing_terminals=z 13;timing_charges=z 23}detail)(z 87));
 visited:=[];
 let failed,d=timing_rows_detailed successors terminal(fun q->q)evidence edges(fun x->x)(z 1)(fun _->Some[z 7])[z 0;z 1] in
 assert(not(fst failed) && List.rev !visited=[0]);
 assert(d={timing_successors=z 1;timing_terminals=z 1;timing_charges=z 0});
 let failed,d=timing_rows_detailed(fun _->None)terminal(fun q->q)evidence edges(fun x->x)(z 1)dims[z 0;z 1] in
 assert(not(fst failed) && d={timing_successors=z 1;timing_terminals=z 0;timing_charges=z 0});
 let failed,d=timing_rows_detailed successors terminal(fun q->q)evidence edges(fun x->x)(z 1)dims[z 8] in
 assert(not(fst failed) && d={timing_successors=z 0;timing_terminals=z 0;timing_charges=z 0});
 print_endline "Indexed timing coverage: memory fixture, one visit per dimension and invalid edge index checked."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof','Extract.v'],cwd=out,check=True)
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel',
                        '-linkpkg','flow_work.mli','flow_work.ml','test.ml','-o','test'],cwd=out,check=True)
        subprocess.run([str(out/'test')],cwd=out,check=True)


if __name__ == '__main__':
    main()
