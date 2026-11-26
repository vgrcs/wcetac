#!/usr/bin/env python3
"""Reproduce supported-profile witnesses; not a runtime or precision benchmark."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
ROOT = Path(__file__).resolve().parent
REPO = ROOT.parents[1]
def sha(p): return hashlib.sha256(p.read_bytes()).hexdigest()
def execute(args, consumer=False):
    p = subprocess.run(list(map(str,args)), capture_output=True, text=True,
                       env=dict(os.environ, PATH='/nonexistent') if consumer else None,
                       timeout=120)
    return dict(command=list(map(str,args)),returncode=p.returncode,stdout=p.stdout,stderr=p.stderr)
def main():
    ap=argparse.ArgumentParser(description=__doc__)
    ap.add_argument('executables',type=Path)
    bins=ap.parse_args().executables.resolve()
    bridge=bins/'cfg_glpk.py'
    assert bridge.read_bytes()==(REPO/'formal/runtime/cfg_glpk.py').read_bytes()
    out=ROOT/'examples/suite';out.mkdir(parents=True,exist_ok=True)
    cases=[];binary_files={bridge}
    inventory=[('cfg','straight','zero','0,4'),('cfg','forward','zero','0'),
               ('cfg','countdown','three','0'),('cfg','increasing','zero','0'),
               ('memory','store-load','cold','0,4'),('memory','countdown-store-load','cold','0')]
    for family,name,model_name,sites in inventory:
        inputs=REPO/'formal/examples'/family
        source=out/(name+'.s');source.write_bytes((inputs/(name+'.s')).read_bytes())
        producer=bins/f'wcetac-{family}-producer'
        checker=bins/f'wcetac-{family}-source-verify'
        binary_files.update([producer,checker])
        for lr in (False,True):
            profile='lr' if lr else 'local';flags=['--lr'] if lr else []
            suffix='.lr.model' if lr else '.model'
            model=out/f'{family}-{model_name}-{profile}.model'
            model.write_bytes((inputs/(model_name+suffix)).read_bytes())
            cert=out/f'{name}-{profile}.cert'
            produced=execute([producer,'--assembly',*flags,source,model,sites,cert,bridge])
            if produced['returncode']!=0: raise RuntimeError(produced)
            checked=execute([checker,'--statistics',*flags,source,model,cert],True)
            if checked['returncode']!=0 or 'CHECK_RESULT=Accepted' not in checked['stdout']:
                raise RuntimeError(checked)
            bound=re.search(r'ACCEPTED_BOUND=(\S+)',checked['stdout'])[1]
            structure=re.search(r'annotations=(\d+) edges=(\d+) count=(\d+)',produced['stderr'])
            cases.append(dict(program=name,family=family,profile=profile,counted_pcs=sites,
                bound=bound,annotations=int(structure[1]),edges=int(structure[2]),count=int(structure[3]),
                certificate_bytes=cert.stat().st_size,producer=produced,checker=checked,
                files={p.name:sha(p) for p in (source,model,cert)}))
    unsupported=out/'unsupported-call.s';unsupported.write_text('bl target\ntarget:\nadd r0, r0, #1\n')
    rejected=execute([bins/'wcetac-cfg-producer','--assembly',unsupported,out/'cfg-zero-local.model',
                      '0',out/'unsupported.cert',bridge])
    assert rejected['returncode']==2 and not (out/'unsupported.cert').exists(),rejected
    report=dict(scope='fresh illustrative supported-profile production/checking; no performance claim',
                cases=cases,unsupported=dict(result=rejected,source_sha256=sha(unsupported)),
                executables={str(p):sha(p) for p in sorted(binary_files)})
    (out/'results.json').write_text(json.dumps(report,indent=2)+'\n')
    rows=[]
    for _,name,_,_ in inventory:
        a,b=[c for c in cases if c['program']==name]
        rows.append(f"{name} & {a['annotations']} & {a['edges']} & ${a['bound']}$ & ${b['bound']}$\\\\")
    table='''\\begin{center}
\\begin{tabular}{lrrrr}
\\toprule Program & Annotations & Edges & Local bound & LR bound\\\\
\\midrule
'''+ '\n'.join(rows)+'''
\\bottomrule
\\end{tabular}
\\end{center}
'''
    (ROOT/'shared/suite-table.tex').write_text(table)
    print(json.dumps([{k:c[k] for k in ('program','profile','bound','annotations','edges')} for c in cases],indent=2))
if __name__=='__main__': main()
