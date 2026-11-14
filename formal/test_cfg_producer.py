#!/usr/bin/env python3
"""Fresh GLPK-backed CFG certificates, checked in a separate executable."""
import argparse
import json
import os
from pathlib import Path
import subprocess
import tempfile
from fractions import Fraction
from build_cfg_producer import build, ROOT


def run(args, code=0, env=None):
    p=subprocess.run(list(map(str,args)),text=True,capture_output=True,timeout=120,env=env)
    if p.returncode != code:
        raise AssertionError((args,p.returncode,p.stdout,p.stderr))
    return p.stdout+p.stderr


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('proofs',type=Path);p.add_argument('output',type=Path)
    a=p.parse_args();out=build(a.proofs.resolve(),a.output.resolve())
    examples=ROOT/'examples/cfg'; bridge=out/'cfg_glpk.py'
    results={}
    # Deliberately verify without external executables on PATH.
    checker_env=dict(os.environ, PATH='/nonexistent')
    with tempfile.TemporaryDirectory(prefix='wcetac-cfg-evidence-') as d:
        d=Path(d)
        for name,model,sites,bound in [('increasing','zero','0',54),('countdown','three','0',34),('straight','zero','0,4',10)]:
            source=examples/(name+'.program'); model=examples/(model+'.model'); cert=d/(name+'.cert')
            produced=run([out/'wcetac-cfg-producer',source,model,sites,cert,bridge])
            checked=run([out/'wcetac-cfg-verify',source,model,cert],env=checker_env)
            assert f'Accepted {bound}/1' in checked
            tokens=cert.read_text().split()
            # Final rational is the claimed objective; understate it.
            tokens[-2]=str(bound-1)
            corrupt=d/'corrupt.cert';corrupt.write_text(' '.join(tokens))
            assert 'InvalidEvidence' in run([out/'wcetac-cfg-verify',source,model,corrupt],1,checker_env)
            corrupt.write_text(cert.read_text()+' 42')
            assert 'InvalidEvidence' in run([out/'wcetac-cfg-verify',source,model,corrupt],1,checker_env)
            other=examples/('three.model' if model.name=='zero.model' else 'zero.model')
            assert 'InvalidEvidence' in run([out/'wcetac-cfg-verify',source,other,cert],1,checker_env)
            results[name]={'producer':produced.strip(),'checker':checked.strip(),'bytes':cert.stat().st_size}
        # No successful certificate is published when independent progress fails.
        loop=d/'loop.program';loop.write_text('57435060 1 4 1 0 3 6 8 0\n')
        absent=d/'no.cert'
        run([out/'wcetac-cfg-producer',loop,examples/'zero.model','0',absent,bridge],2)
        assert not absent.exists()
        # Exercise GLPK on a cyclic graph: a bounded positive self-loop plus exit.
        graph=d/'cyclic.graph';graph.write_text('2 0 1 2 0 0 3 2 0 1 1 1')
        witness=d/'cyclic.witness';run(['python3',bridge,graph,witness])
        ns=list(map(int,witness.read_text().split()));qs=[Fraction(*ns[i:i+2]) for i in range(0,len(ns),2)]
        assert qs[:2]==[3,1] and qs[-1]==7
        x=qs[:2];pot=qs[2:4];lower=qs[4:6];upper=qs[6:8]
        assert all(v>=0 for v in lower+upper)
        assert -lower[0]+upper[0]==2 and pot[0]-pot[1]-lower[1]+upper[1]==1
        assert pot[0]-pot[1]+3*upper[0]+upper[1]==7
        results['cyclic_glpk']={'bound':7,'primal':[str(v) for v in x]}
    report={'passed':True,'separate_consumer_without_solver':True,'cases':results}
    (out/'producer-report.json').write_text(json.dumps(report,indent=2)+'\n')
    print(json.dumps(report,indent=2))

if __name__=='__main__':main()
