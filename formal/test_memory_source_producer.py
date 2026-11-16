#!/usr/bin/env python3
"""Source-level memory production and independent local/LR acceptance."""
import argparse
import json
import os
from pathlib import Path
import tempfile
from test_cfg_producer import run, ROOT


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('build',type=Path)
    out=parser.parse_args().build.resolve()
    examples=ROOT/'examples/memory'
    env=dict(os.environ,PATH='/nonexistent')
    results=[]
    with tempfile.TemporaryDirectory(prefix='wcetac-memory-source-')as directory:
        tmp=Path(directory)
        for name,sites in [('store-load','0,4'),('countdown-store-load','0')]:
            source=examples/(name+'.s')
            for lr in [False,True]:
                flags=['--lr']if lr else []
                model=examples/('cold.lr.model'if lr else 'cold.model')
                cert=tmp/'source.cert'
                produced=run([out/'wcetac-memory-producer','--assembly',*flags,source,model,sites,cert,out/'cfg_glpk.py'])
                checker=[out/'wcetac-memory-source-verify',*flags]
                checked=run([*checker,source,model,cert],env=env)
                assert 'CHECK_RESULT=Accepted'in checked
                assert ('count=3'if name.startswith('countdown')else 'count=2')in produced
                changed=tmp/'changed.s'
                changed.write_text(source.read_text().replace('[r0]','[r0, #4]',1))
                assert 'InvalidEvidence'in run([*checker,changed,model,cert],1,env)
                changed.write_text(source.read_text()+'\nldr r2, [r0\n')
                assert 'InvalidEvidence'in run([*checker,changed,model,cert],1,env)
                tokens=cert.read_text().split();tokens[-2]=str(int(tokens[-2])-int(tokens[-1]))
                bad=tmp/'bad.cert';bad.write_text(' '.join(tokens))
                assert 'InvalidEvidence'in run([*checker,source,model,bad],1,env)
                results.append(dict(program=name,lr=lr,producer=produced.strip(),checker=checked.strip()))
        absent=tmp/'absent.cert'
        for text in ['loop:\nstr r1, [r0]\nb loop\n','ldr r2, [r0, #2]\n','ldr r2, [r0]!\n','ldr r2, [r0], #4\n']:
            source=tmp/'unsupported.s';source.write_text(text)
            run([out/'wcetac-memory-producer','--assembly',source,examples/'cold.model','0',absent,out/'cfg_glpk.py'],2)
            assert not absent.exists()
    report=dict(passed=True,independent_source_loading=True,cases=results)
    (out/'memory-source-report.json').write_text(json.dumps(report,indent=2)+'\n')
    print(json.dumps(report,indent=2))


if __name__=='__main__':main()
