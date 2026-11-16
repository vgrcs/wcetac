#!/usr/bin/env python3
"""Real producer -> CLI -> independent kernel, across typed/source and local/LR."""
import argparse
import json
import os
from pathlib import Path
import subprocess
import tempfile
ROOT=Path(__file__).resolve().parents[1]


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('executable',type=Path);parser.add_argument('kernels',type=Path);parser.add_argument('lr_checker',type=Path)
    a=parser.parse_args();exe=a.executable.resolve();kernels=a.kernels.resolve()
    env=dict(os.environ,WCETAC_CFG_PRODUCER=str(kernels/'wcetac-cfg-producer'),
        WCETAC_MEMORY_PRODUCER=str(kernels/'wcetac-memory-producer'),
        WCETAC_CFG_KERNEL=str(kernels/'wcetac-cfg-verify'),WCETAC_MEMORY_KERNEL=str(kernels/'wcetac-memory-verify'),
        WCETAC_CFG_SOURCE_KERNEL=str(kernels/'wcetac-cfg-source-verify'),
        WCETAC_MEMORY_SOURCE_KERNEL=str(kernels/'wcetac-memory-source-verify'),
        WCETAC_LR_KERNEL=str(a.lr_checker.resolve()))
    def run(command,environment=env,success=True):
        p=subprocess.run([str(exe),*map(str,command)],env=environment,text=True,capture_output=True,timeout=180)
        assert (p.returncode==0)==success,(command,p.returncode,p.stdout,p.stderr)
        return p.stdout+p.stderr
    reports=[]
    with tempfile.TemporaryDirectory(prefix='wcetac-cfg-cli-runtime-')as directory:
        d=Path(directory)
        for memory in [False,True]:
            for assembly in [False,True]:
                for shared in [False,True]:
                    profile=('cfg-memory-assembly'if memory and assembly else 'cfg-memory'if memory else 'cfg-assembly'if assembly else 'cfg-register')+('-lr'if shared else '')
                    examples=ROOT/'formal/examples'/('memory'if memory else 'cfg')
                    source=examples/(('store-load'if memory else 'straight')+('.s'if assembly else '.program'))
                    model=examples/(('cold'if memory else 'zero')+('.lr.model'if shared else '.model'))
                    cert=d/(profile+'.cert')
                    base=['--profile='+profile,'--model-file',model,source]
                    generated=run([*base,'--certificate',cert])
                    assert 'CERTIFICATE VALIDATION: OK'in generated and cert.exists()
                    # Verification must not use the producer, GLPK bridge or PATH.
                    verify_env=dict(env,PATH='/nonexistent',WCETAC_CFG_PRODUCER='/nonexistent/producer',
                        WCETAC_MEMORY_PRODUCER='/nonexistent/producer',WCETAC_GLPK_BRIDGE='/nonexistent/bridge')
                    verified=run([*base,'--verify',cert],verify_env)
                    assert 'CERTIFICATE VALIDATION: OK'in verified
                    bad=d/'bad.cert';tokens=cert.read_text().split();tokens[-2]=str(int(tokens[-2])-int(tokens[-1]));bad.write_text(' '.join(tokens))
                    rejected=run([*base,'--verify',bad],verify_env,False)
                    assert 'INVALID EVIDENCE'in rejected
                    reports.append(dict(profile=profile,generation=generated.strip(),verification=verified.strip()))
        # Default all-sites inference requires scale three/five, not a fixed r0 potential.
        for memory in [False,True]:
            examples=ROOT/'formal/examples'/('memory'if memory else 'cfg')
            source=examples/('countdown-store-load.s'if memory else 'countdown.s')
            model=examples/('cold.lr.model'if memory else 'three.lr.model')
            profile='cfg-memory-assembly-lr'if memory else 'cfg-assembly-lr'
            cert=d/('loop-memory.cert'if memory else 'loop-register.cert')
            output=run(['--profile='+profile,'--model-file',model,source,'--certificate',cert])
            assert 'CERTIFICATE VALIDATION: OK'in output
            assert ('count=15'if memory else 'count=9')in output,output
            reports.append(dict(profile=profile,loop=True,generation=output.strip()))
    report=dict(passed=True,independent_verification_without_optimizer=True,cases=reports)
    (kernels/'cli-runtime-report.json').write_text(json.dumps(report,indent=2)+'\n')
    print(json.dumps(report,indent=2))


if __name__=='__main__':main()
