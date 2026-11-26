#!/usr/bin/env python3
"""Build the untrusted CFG producer and independent extracted consumer.
Run in the pinned opam switch, after compiling required proof modules.
"""
from runtime_paths import runtime_source
import argparse
from pathlib import Path
import shutil
import subprocess
import re

ROOT=Path(__file__).resolve().parent

def build(proofs, output):
    output.mkdir(parents=True, exist_ok=True)
    shutil.copy2(ROOT/'extraction/ExtractCfgProducer.v',output/'ExtractCfgProducer.v')
    search=(runtime_source('assembly_order_search.ml')).read_text().replace('open Assembly_order_source','open Cfg_producer_kernel',1)
    (output/'cfg_order_search.ml').write_text(search)
    for f in ['cfg_producer_common.ml','cfg_producer.ml','memory_producer.ml','cfg_verify.ml','cfg_source_verify.ml','memory_source_verify.ml','memory_verify.ml','cfg_glpk.py']:
        shutil.copy2(runtime_source(f),output/f)
    subprocess.run(['rocq','c','-Q',str(proofs),'WcetProof','-R',str(proofs/'menhirlib'),'MenhirLib','ExtractCfgProducer.v'],cwd=output,check=True)
    for consumer in ['cfg_verified.ml', 'memory_verified.ml', 'cfg_source_verified.ml', 'memory_source_verified.ml']:
        kernel=(output/consumer).read_text()
        for forbidden in ['order_infer','value_expand','Queue.','Hashtbl.','glpk','potential_infer','integer_list_lookup','potential_offset','order_covered']:
            if forbidden in kernel: raise RuntimeError('producer leaked into '+consumer+': '+forbidden)
        profile = 'memory' if consumer.startswith('memory') else 'cfg'
        image = profile + '_problem_work'
        body = re.search(r'^let ' + image + r' input =\n(.*?)(?=^\(\*\*|^let |\Z)',
                         kernel, re.S | re.M)
        field = 'memory_cfg_image' if profile == 'memory' else 'cfg_local_program'
        if (body is None or
            not re.search(r'let code = integer_table_with_work input\.' + profile + r'_input_code in', body.group(1)) or
            body.group(1).count('integer_table_with_work') != 1 or
            not re.search(field + r' = \(fun pc ->\s*integer_lookup \(fst code\) pc\)', body.group(1))):
            raise RuntimeError('measured program table is not shared by the lookup closure: '+consumer)
        for lookup in ['indexed_offset', 'indexed_site']:
            # Both the reference and measured closure must prepare the table
            # outside the per-key function. Extraction may retain either route.
            found = False
            for symbol in [lookup, lookup + '_work', lookup + '_queries']:
                body = re.search(r'^let ' + symbol + r' \w+ =\n(.*?)(?=^\(\*\*|^let |\Z)',
                                 kernel, re.S | re.M)
                if body is None:
                    continue
                found = True
                closure = re.search(r'\n\s*\(\(?fun pc ->', body.group(1))
                prefix = body.group(1)[:closure.start()] if closure else ''
                suffix = body.group(1)[closure.end():] if closure else ''
                constructor = 'integer_table_with_work' if symbol.endswith(('_work', '_queries')) else 'integer_table'
                if closure is None or constructor not in prefix or 'integer_table' in suffix:
                    raise RuntimeError('count table is not shared by its lookup closure: ' + consumer + ':' + symbol)
            if not found:
                raise RuntimeError('missing count lookup closure: ' + consumer + ':' + lookup)
    base=['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel,unix','-linkpkg']
    subprocess.run(base+['cfg_producer_kernel.mli','cfg_producer_kernel.ml','cfg_order_search.ml','cfg_producer_common.ml','cfg_producer.ml','-o','wcetac-cfg-producer'],cwd=output,check=True)
    subprocess.run(base+['cfg_verified.mli','cfg_verified.ml','cfg_verify.ml','-o','wcetac-cfg-verify'],cwd=output,check=True)
    subprocess.run(base+['cfg_producer_kernel.mli','cfg_producer_kernel.ml','cfg_order_search.ml','cfg_producer_common.ml','memory_producer.ml','-o','wcetac-memory-producer'],cwd=output,check=True)
    subprocess.run(base+['memory_verified.mli','memory_verified.ml','memory_verify.ml','-o','wcetac-memory-verify'],cwd=output,check=True)
    subprocess.run(base+['cfg_source_verified.mli','cfg_source_verified.ml','cfg_source_verify.ml','-o','wcetac-cfg-source-verify'],cwd=output,check=True)
    subprocess.run(base+['memory_source_verified.mli','memory_source_verified.ml','memory_source_verify.ml','-o','wcetac-memory-source-verify'],cwd=output,check=True)
    return output

if __name__=='__main__':
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('proofs',type=Path);p.add_argument('output',type=Path)
    a=p.parse_args();print(build(a.proofs.resolve(),a.output.resolve()))
