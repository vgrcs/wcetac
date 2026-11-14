#!/usr/bin/env python3
"""Independent executable evidence transport and mutation checks."""
import argparse
import copy
from pathlib import Path
import subprocess
import tempfile
import shutil


def decode(path):
    stream=iter(path.read_text().splitlines())
    take=lambda: next(stream)
    integer=lambda: int(take())
    def items(f): return [f() for _ in range(integer())]
    def pair(): return [take(),take()]
    def row(): return dict(pc=take(),zero=take(),signed=take(),unsigned=take(),registers=items(pair))
    def alt():
        a=dict(flag=take(),rows=items(row))
        if version.endswith('-2'): a['forms']=items(lambda:[take(),items(pair)])
        a.update(terms=items(pair),offsets=items(pair),upper=take(),ranks=items(pair),cap=take())
        return a
    version=take()
    d=dict(version=version,profile=take(),source=take(),total=take(),sites=items(take),initial=items(lambda:[take(),take(),take()]),alternatives=items(alt))
    assert list(stream)==[]
    return d


def encode(path,d):
    out=[]
    def put(x): out.append(str(x))
    def items(xs,f): put(len(xs)); [f(x) for x in xs]
    def pair(x): [put(y) for y in x]
    def row(r):
        for k in ['pc','zero','signed','unsigned']: put(r[k])
        items(r['registers'],pair)
    def alt(a):
        put(a['flag']);items(a['rows'],row)
        if d['version'].endswith('-2'): items(a['forms'],lambda f:(put(f[0]),items(f[1],pair)))
        items(a['terms'],pair);items(a['offsets'],pair)
        put(a['upper']);items(a['ranks'],pair);put(a['cap'])
    for k in ['version','profile','source','total']: put(d[k])
    items(d['sites'],put);items(d['initial'],pair);items(d['alternatives'],alt)
    path.write_text('\n'.join(out)+'\n')


def main():
    p=argparse.ArgumentParser(description=__doc__);p.add_argument('runtime',type=Path);args=p.parse_args()
    producer=args.runtime.resolve()/'wcetac-assembly-order-counts';verifier=args.runtime.resolve()/'wcetac-assembly-order-verify'
    checks=0
    with tempfile.TemporaryDirectory(prefix='wcetac-evidence-') as td:
        root=Path(td);source=root/'program.s';cert=root/'valid.cert';mut=root/'mutated.cert'
        source.write_text('loop:;add r0,r0,#1;cmp r0,#5;blt loop')
        options=['0','--initial','0','0','0','--termination']
        subprocess.run([str(producer),str(source),*options,'--export',str(cert)],check=True,capture_output=True)
        base=decode(cert)
        def check(path,accepted,opts=options):
            nonlocal checks
            result=subprocess.run([str(verifier),str(source),str(path),*opts],capture_output=True,text=True,timeout=30)
            assert result.returncode==(0 if accepted else 2),(result.stdout,result.stderr)
            assert ('RESULT=TerminatingCountBound' if accepted else 'RESULT=InvalidEvidence') in result.stdout,result.stdout
            checks+=1
        # Run an isolated copy; neither producer nor external build is needed.
        isolated=root/'checker-only';shutil.copy2(verifier,isolated);verifier=isolated
        check(cert,True)
        # Different independently supplied assumptions must not be accepted.
        check(cert,False,['0','--termination'])
        check(cert,False,['4','--initial','0','0','0','--termination'])
        source.write_text('loop:;add r0,r0,#1;cmp r0,#6;blt loop');check(cert,False)
        source.write_text('loop:;add r0,r0,#1;cmp r0,#5;blt loop')
        def mutation(f,accepted=False):
            d=copy.deepcopy(base);f(d);encode(mut,d);check(mut,accepted)
        mutation(lambda d:d.update(version='WCETAC-ORDER-EVIDENCE-999'))
        mutation(lambda d:d.update(profile='another-machine'))
        mutation(lambda d:d.update(alternatives=d['alternatives'][:1]))
        mutation(lambda d:d['alternatives'][0].update(upper='4'))
        mutation(lambda d:d['alternatives'][0].update(rows=[]))
        mutation(lambda d:d['alternatives'][0].update(ranks=[],cap='0'))
        mutation(lambda d:d['alternatives'][0].update(terms=[['0','1']]))
        mutation(lambda d:d['alternatives'][0].update(terms=[['15','1']]))
        mutation(lambda d:d['alternatives'][0]['rows'][0].update(registers=[]))
        mutation(lambda d:d['alternatives'][0]['rows'][0].update(signed='7'))
        mutation(lambda d:d['alternatives'][0]['rows'][0]['registers'].__setitem__(0,['5','2']))
        # A larger valid bound and nonminimal progress ranks remain admissible.
        mutation(lambda d:[a.update(upper='99') for a in d['alternatives']],True)
        mutation(lambda d:[a.update(ranks=[[pc,str(int(r)+3)] for pc,r in a['ranks']],cap=str(int(a['cap'])+3)) for a in d['alternatives']],True)
        def widen_values(d):
            for a in d['alternatives']:
                for r in a['rows']:
                    if r['pc']=='0': r['registers'][0][0]='-1'
                    if r['pc']=='4': r['registers'][0][0]='0'
                    if r['pc']=='8' and r['signed']=='1': r['registers'][0][0]='0'
        mutation(widen_values,True)
        mut.write_text(cert.read_text()+'extra\n');check(mut,False)
        mut.write_text(cert.read_text()[:100]);check(mut,False)
        source.write_text('outer:;add r1,r2,#5;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer')
        nested_opts=['4','--initial','0','3','3','--initial','1','0','0','--initial','2','0','0','--termination']
        subprocess.run([str(producer),str(source),*nested_opts,'--export',str(cert)],check=True,capture_output=True)
        check(cert,True,nested_opts)
        nested=decode(cert)
        for a in nested['alternatives']: a['upper']='14'
        encode(mut,nested);check(mut,False,nested_opts)
        nested=decode(cert)
        for a in nested['alternatives']:
            for term in a['terms']:
                if term[0]=='0': term[1]='4'
        encode(mut,nested);check(mut,False,nested_opts)
        loc_opts=['4','--initial','0','3','3','--initial','2','0','0','--termination']
        subprocess.run([str(producer),str(source),*loc_opts,'--location-potential','--export',str(cert)],check=True,capture_output=True)
        check(cert,True,loc_opts)
        location=decode(cert)
        assert location['version']=='WCETAC-ORDER-EVIDENCE-2'
        assert all(a['upper']=='15' for a in location['alternatives'])
        broken=copy.deepcopy(location)
        for a in broken['alternatives']: a['upper']='14'
        encode(mut,broken);check(mut,False,loc_opts)
        broken=copy.deepcopy(location)
        for a in broken['alternatives']:
            for pc,terms in a['forms']:
                if pc=='0': terms.append(['1','1'])
        encode(mut,broken);check(mut,False,loc_opts)
        broken=copy.deepcopy(location)
        broken['alternatives'][0]['forms']=[]
        encode(mut,broken);check(mut,False,loc_opts)
        # Version relabelling must not reinterpret a v2 payload as v1.
        mut.write_text(cert.read_text().replace('EVIDENCE-2','EVIDENCE-1',1));check(mut,False,loc_opts)
        source.write_text(source.read_text().replace('add r1,r2,#5','add r1,r2,#0'))
        input_opts=['4','--initial','0','1','3','--initial','2','1','5','--termination']
        subprocess.run([str(producer),str(source),*input_opts,'--location-potential','--export',str(cert)],check=True,capture_output=True)
        check(cert,True,input_opts)
        inp=decode(cert)
        assert all(a['upper']=='15' for a in inp['alternatives'])
        for a in inp['alternatives']: a['upper']='14'
        encode(mut,inp);check(mut,False,input_opts)
        check(cert,False,['4','--initial','0','1','3','--initial','2','1','6','--termination'])
        # Successful verification does not require the producer to be present:
        # the verifier is a separate process linked only against checker + codec.
    print(f'evidence transport: {checks} checks passed')

if __name__=='__main__': main()
