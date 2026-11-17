#!/usr/bin/env python3
"""Check retained consumer counters on fresh register and memory evidence."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile

ROOT = Path(__file__).resolve().parent


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('proofs', type=Path)
    parser.add_argument('producer', type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix='wcetac-consumer-work-') as directory:
        out = Path(directory)
        extraction = (ROOT/'extraction/ExtractLRConsumer.v').read_text()
        extraction = extraction.replace('LRDiagnostic CollectingBudget',
            'LRDiagnostic CfgAssemblyCheck MemoryAssemblyCheck CfgDiagnosticBytes MemoryPipelineDiagnosticBytes CollectingBudget ConsumerWork ValidationWork ValidationCostModel TimingValidationCosts ConsumerCompleteCosts CfgValidationWork ProgramSupportWork')
        extraction = extraction[:extraction.index('Extraction "lr_verified.ml"')] + '''
Extraction "measured.ml" cfg_diagnostic_bytes_work memory_diagnostic_bytes_work
 cfg_lr_diagnostic_bytes_work memory_lr_diagnostic_bytes_work
 cfg_source_diagnostic_bytes_work memory_source_diagnostic_bytes_work
 cfg_source_lr_diagnostic_bytes_work memory_source_lr_diagnostic_bytes_work
 collecting_default_limits consumer_units cfg_validation_next validation_zero
 cfg_code_supported_work memory_code_supported_work consumer_priced_units consumer_all_priced_units consumer_complete_units.
'''
        (out/'Extract.v').write_text(extraction)
        (out/'test.ml').write_text('''
open Big_int_Z
open Measured
let z = big_int_of_int
let positive x = gt_big_int x (z 0)
let read path =
 let channel=open_in_bin path in
 let text=really_input_string channel(in_channel_length channel) in
 close_in channel;List.init(String.length text)(String.get text)
let check_details w =
 let v=w.consumer_validation in
 let p=v.validation_pipeline_detail and a=v.validation_values_detail in
 assert(eq_big_int(local_work_units p)v.validation_pipeline);
 assert(eq_big_int(local_work_units a)v.validation_values);
 let zero={local_rows=z 0;local_references=z 0;local_lookups=z 0;
 local_initializations=z 0;local_admissions=z 0;local_transfers=z 0;local_inclusions=z 0} in
 let pp={zero with local_transfers=z 17;local_inclusions=z 11} in
 let vp={zero with local_transfers=z 7;local_inclusions=z 5} in
 let surcharge=List.fold_left add_big_int(z 0)
 [mult_big_int(z 17)p.local_transfers;mult_big_int(z 11)p.local_inclusions;
 mult_big_int(z 7)a.local_transfers;mult_big_int(z 5)a.local_inclusions] in
 assert(eq_big_int(consumer_priced_units pp vp w)(add_big_int(consumer_units w)surcharge));
 let t=v.validation_timing_detail in
 let tp={timing_successors=z 19;timing_terminals=z 13;timing_charges=z 23} in
 let timing=List.fold_left add_big_int(z 0)[mult_big_int(z 19)t.timing_successors;
 mult_big_int(z 13)t.timing_terminals;mult_big_int(z 23)t.timing_charges] in
 assert(eq_big_int(consumer_all_priced_units pp vp tp w)(add_big_int(consumer_priced_units pp vp w)timing));
 let residual=add_big_int (mult_big_int(z 29)v.validation_count_rows)
   (mult_big_int(z 31)(add_big_int v.validation_shape
      (add_big_int v.validation_preparation v.validation_entry_checks))) in
 assert(eq_big_int(consumer_complete_units pp vp tp (z 29)(z 31) w)
   (add_big_int(consumer_all_priced_units pp vp tp w)residual))
let check_work w =
 check_details w;
 assert(positive w.consumer_documents && positive w.consumer_decoding &&
 positive w.consumer_budget && positive w.consumer_binding);
 let v=w.consumer_validation in
 List.iter(fun n->assert(positive n)) [v.validation_shape;v.validation_preparation;
 v.validation_pipeline;v.validation_values;v.validation_count_rows;
 v.validation_timing_rows;v.validation_capacity_edges;v.validation_lp]
let () =
 let instruction=OrderBranch(Always,z 0) in
 assert(cfg_code_supported_work [z 0,instruction;z 4,instruction]=(true,z 5));
 assert(cfg_code_supported_work [z (-1),instruction;z 4,instruction]=(false,z 2));
 assert(memory_code_supported_work [z 0,MemoryCfgOrder instruction;z 4,MemoryCfgOrder instruction]=(true,z 5));
 assert(memory_code_supported_work [z (-1),MemoryCfgOrder instruction;z 4,MemoryCfgOrder instruction]=(false,z 2));
 let called=ref false in
 let result,_=cfg_validation_next (CfgComponentInvalid CfgInvariant,validation_zero)
 (fun _->called:=true;(CfgComponentValid,validation_zero)) in
 assert(result=CfgComponentInvalid CfgInvariant && not !called);
 let p=read Sys.argv.(2) and m=read Sys.argv.(3) and c=read Sys.argv.(4) in
 let run c = match Sys.argv.(1) with
 | "cfg" -> let r,w=cfg_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with CfgAccepted _->true|_->false),w)
 | "memory" -> let r,w=memory_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with MemoryAccepted _->true|_->false),w)
 | "cfg-lr" -> let r,w=cfg_lr_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with LRAccepted _->true|_->false),w)
 | "memory-lr" -> let r,w=memory_lr_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with LRAccepted _->true|_->false),w)
 | "cfg-source" -> let r,w=cfg_source_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with CfgAccepted _->true|_->false),w)
 | "memory-source" -> let r,w=memory_source_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with MemoryAccepted _->true|_->false),w)
 | "cfg-source-lr" -> let r,w=cfg_source_lr_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with LRAccepted _->true|_->false),w)
 | "memory-source-lr" -> let r,w=memory_source_lr_diagnostic_bytes_work collecting_default_limits p m c in
   ((match r with LRAccepted _->true|_->false),w)
 | _ -> failwith "unknown profile" in
 let valid,w=run c in
 assert(valid); check_work w;
 let bad,bw=run(read Sys.argv.(5)) in
 assert(not bad);check_details bw;
 let multiplier=if List.mem Sys.argv.(1) ["cfg-lr";"memory-lr";"cfg-source-lr";"memory-source-lr"] then 2 else 1 in
 assert(eq_big_int bw.consumer_validation.validation_lp
 (mult_big_int(z multiplier)w.consumer_validation.validation_lp));
 let limits={collecting_document_limit=z 0;collecting_obligation_limit=z 0} in
 let r,w=cfg_diagnostic_bytes_work limits p m c in
 assert(r=CfgUnknown CfgDocumentLimit && eq_big_int w.consumer_decoding(z 0));
 assert(eq_big_int w.consumer_budget(z 0) && eq_big_int w.consumer_binding(z 0));
 let r,w=cfg_diagnostic_bytes_work collecting_default_limits p m ['x'] in
 assert(r=CfgInvalidEvidence CfgEncoding && positive w.consumer_decoding);
 assert(eq_big_int w.consumer_budget(z 0) && eq_big_int w.consumer_binding(z 0));
 print_endline "Retained work: acceptance, early document failure, malformed packet and short-circuit callbacks."
''')
        subprocess.run(['rocq','c','-Q',str(args.proofs.resolve()),'WcetProof','-R',str(args.proofs.resolve()/'menhirlib'),'MenhirLib','Extract.v'],cwd=out,check=True)
        kernel=(out/'measured.ml').read_text()
        for forbidden in ('glpk', 'worklist', 'stabilize', 'infer_'):
            assert forbidden not in kernel, forbidden
        subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel',
                        '-linkpkg','measured.mli','measured.ml','test.ml','-o','test'],cwd=out,check=True)
        producer=args.producer.resolve()
        for profile,name,model,sites,exe in [
            ('cfg','straight','zero','0,4','wcetac-cfg-producer'),
            ('memory','store-load','cold','0,4','wcetac-memory-producer')]:
            for assembly in (False,True):
                program=ROOT/'examples'/profile/(name+('.s' if assembly else '.program'))
                for lr in (False,True):
                    model_file=ROOT/'examples'/profile/(model+('.lr.model' if lr else '.model'))
                    certificate=out/(profile+'.cert')
                    command=[str(producer/exe)]+(['--assembly'] if assembly else [])+(['--lr'] if lr else [])
                    subprocess.run(command+[str(program),str(model_file),sites,
                                    str(certificate),str(producer/'cfg_glpk.py')],check=True)
                    tokens=certificate.read_text().split()
                    tokens[-2]=str(int(tokens[-2])-int(tokens[-1]))
                    bad=out/'understated.cert';bad.write_text(' '.join(tokens))
                    label=profile+('-source' if assembly else '')+('-lr' if lr else '')
                    subprocess.run([str(out/'test'),label,str(program),
                                    str(model_file),str(certificate),str(bad)],
                                   env=dict(os.environ,PATH='/nonexistent'),check=True)




if __name__ == '__main__':
    main()
