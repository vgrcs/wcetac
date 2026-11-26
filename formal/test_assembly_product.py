#!/usr/bin/env python3
"""Build and test the extracted recognized-loop symbolic product checker."""
from runtime_paths import runtime_source
import argparse
import json
import os
from pathlib import Path
import shutil
import subprocess

ROOT=Path(__file__).resolve().parent
SOURCE='outer:;add r1,r2,#0;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer'

def main():
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('build_dir',type=Path);p.add_argument('--report',type=Path);args=p.parse_args()
    build=args.build_dir.resolve();work=build/'assembly-product-runtime'
    if work==ROOT or ROOT in work.parents: p.error('build must be external to formal sources')
    work.mkdir(parents=True,exist_ok=True)
    for f in [ROOT/'extraction/ExtractAssemblyProduct.v',runtime_source('assembly_product_driver.ml')]: shutil.copy2(f,work/f.name)
    subprocess.run([os.environ.get('WCETAC_ROCQ','rocq'),'c','-Q',str(build),'WcetProof','-R',str(build/'menhirlib'),'MenhirLib','ExtractAssemblyProduct.v'],cwd=work,check=True)
    extracted=(work/'assembly_product.ml').read_text()
    for forbidden in ['order_value_iterate','order_value_expand','order_infer','affine_candidates','nested_step','nested_rank']:
        assert forbidden not in extracted,forbidden
    executable=work/'wcetac-assembly-product-bound'
    subprocess.run(['ocamlfind','ocamlopt','-thread','-package','zarith,rocq-runtime.kernel','-linkpkg','assembly_product.mli','assembly_product.ml','assembly_product_driver.ml','-o',str(executable)],cwd=work,check=True)
    records=[]
    def check(name,nl,nh,ml,mh,bound=None,result='SymbolicProductBound',source=SOURCE):
        path=work/(name+'.s');path.write_text(source)
        command=[str(executable),str(path),*[str(x) for x in (nl,nh,ml,mh)],*([] if bound is None else [str(bound)])]
        run=subprocess.run(command,text=True,capture_output=True,timeout=30)
        fields=dict(line.split('=',1) for line in run.stdout.splitlines() if '=' in line)
        assert run.returncode==(0 if result=='SymbolicProductBound' else 2),(name,run.stdout,run.stderr)
        assert fields.get('RESULT')==result,(name,fields)
        if result=='SymbolicProductBound':
            assert fields['FORMULA']=='initial(r0)*initial(r2)' and fields['BOUND']==str(nh*mh if bound is None else bound)
            assert fields['INITIAL_FLAGS']=='unconstrained' and fields['OTHER_REGISTERS']=='unconstrained'
        records.append({'name':name,'result':result})
    check('box',1,3,1,5)
    check('singleton',3,3,5,5)
    check('unit',1,1,1,1)
    check('trillion',1,10**6,1,10**6)
    check('word-max',1,2147483647,1,2147483647)
    check('looser-bound',1,3,1,5,99)
    check('understated',1,3,1,5,14,'InvalidEvidence')
    check('zero-outer',0,3,1,5,result='InvalidEvidence')
    check('zero-inner',1,3,0,5,result='InvalidEvidence')
    check('negative',-1,3,1,5,result='InvalidEvidence')
    check('empty',4,3,1,5,result='InvalidEvidence')
    check('out-of-range',1,2147483648,1,5,result='InvalidEvidence')
    check('reset-changed',1,3,1,5,result='Unknown',source=SOURCE.replace('r1,r2,#0','r1,r2,#1'))
    check('guard-changed',1,3,1,5,result='Unknown',source=SOURCE.replace('bgt inner','bge inner'))
    check('limit-mutated',1,3,1,5,result='Unknown',source=SOURCE.replace('sub r0,r0,#1','sub r2,r2,#1'))
    check('missing-instruction',1,3,1,5,result='Unknown',source=SOURCE.replace('cmp r1,#0;',''))
    check('trailing-invalid',1,3,1,5,result='Unknown',source=SOURCE+';]')
    check('comments-labels',1,3,1,5,source='@ recognized by instructions, not byte equality\n'+SOURCE.replace('outer','again').replace('inner','inside'))
    if args.report: args.report.write_text(json.dumps({'passed':True,'checks':records,'executable':str(executable),'scope':'recognized positive-input seven-instruction loop; exact symbolic product and termination'},indent=2)+'\n')
    print(f'symbolic assembly product: {len(records)} checks passed')

if __name__=='__main__': main()
