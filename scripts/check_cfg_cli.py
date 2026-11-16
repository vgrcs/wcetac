#!/usr/bin/env python3
"""Exercise explicit CFG dispatch and distrust of producer/kernel output."""
import argparse
import json
import os
from pathlib import Path
import subprocess
import tempfile


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument('executable',type=Path)
    executable=parser.parse_args().executable.resolve()
    with tempfile.TemporaryDirectory(prefix='wcetac-cfg-cli-')as directory:
        root=Path(directory);log=root/'calls.jsonl'
        producer=root/'producer';consumer=root/'consumer'
        producer.write_text('''#!/usr/bin/env python3
import os,sys,json
with open(os.environ['CFG_LOG'],'a')as f:f.write(json.dumps(['producer']+sys.argv[1:])+'\\n')
sys.exit(1 if os.environ.get('CFG_MODE')=='producer-fail' else 0)
''')
        consumer.write_text('''#!/usr/bin/env python3
import os,sys,json
with open(os.environ['CFG_LOG'],'a')as f:f.write(json.dumps(['consumer']+sys.argv[1:])+'\\n')
mode=os.environ.get('CFG_MODE','accepted')
print('PROFILE='+('wrong'if mode=='wrong-profile'else os.environ['CFG_MARKER']))
print('CHECK_RESULT='+({'invalid':'InvalidEvidence','unknown':'Unknown'}.get(mode,'Accepted')))
print('ACCEPTED_BOUND='+('7/0'if mode=='bad-bound'else '7/2'))
if mode=='duplicate':print('ACCEPTED_BOUND=9/2')
sys.exit(1 if mode in ['invalid','unknown','nonzero']else 0)
''')
        producer.chmod(0o755);consumer.chmod(0o755)
        program=root/'program with spaces';model=root/'independent model';cert=root/'certificate';bridge=root/'bridge'
        for p in [program,model]:p.write_text('independent input')
        env=dict(os.environ,CFG_LOG=str(log))
        for name in ['CFG','MEMORY']:
            env['WCETAC_'+name+'_PRODUCER']=str(producer)
            env['WCETAC_'+name+'_KERNEL']=str(consumer)
            env['WCETAC_'+name+'_SOURCE_KERNEL']=str(consumer)
        env['WCETAC_LR_KERNEL']=str(consumer)
        env['WCETAC_GLPK_BRIDGE']=str(bridge)
        cases=0
        for memory in [False,True]:
            for assembly in [False,True]:
                for shared in [False,True]:
                    profile=('cfg-memory-assembly'if memory and assembly else 'cfg-memory'if memory else 'cfg-assembly'if assembly else 'cfg-register')+('-lr'if shared else '')
                    marker=(('cfg-memory-assembly'if memory else 'cfg-assembly')+('-lr-v3'if shared else '-local-v3') if assembly else ('cfg-memory-lr-v3'if memory else 'cfg-lr-v3')if shared else 'cfg-memory-local-v3'if memory else 'cfg-register-local-v3')
                    env['CFG_MARKER']=marker
                    base=[str(executable),'--profile='+profile,'--model-file',str(model),str(program)]
                    def run(extra,mode='accepted'):
                        log.write_text('');r=subprocess.run(base+extra,env=dict(env,CFG_MODE=mode),capture_output=True,text=True,timeout=20)
                        calls=[json.loads(x)for x in log.read_text().splitlines()]
                        return r,calls
                    result,calls=run(['--certificate',str(cert)])
                    assert result.returncode==0,(profile,result.stdout,result.stderr)
                    pargs=(['--assembly']if assembly else [])+(['--lr']if shared else [])
                    cargs=(['--lr']if shared else [])if assembly else ([('memory'if memory else 'cfg')]if shared else [])
                    assert calls==[['producer',*pargs,str(program),str(model),'all',str(cert),str(bridge)],['consumer',*cargs,str(program),str(model),str(cert)]],calls
                    result,calls=run(['--verify',str(cert)])
                    assert result.returncode==0 and len(calls)==1 and calls[0][0]=='consumer'
                    for mode in ['wrong-profile','bad-bound','duplicate','nonzero','invalid','unknown']:
                        result,calls=run(['--verify',str(cert)],mode)
                        assert result.returncode!=0 and len(calls)==1,(profile,mode,result.stdout)
                    result,calls=run(['--certificate',str(cert)],'producer-fail')
                    assert result.returncode!=0 and len(calls)==1 and calls[0][0]=='producer'
                    result,calls=run(['--verify',str(cert),'--lr-rate=2'])
                    assert result.returncode!=0 and not calls
                    cases+=1
        print(f'Passed {cases} CFG profile dispatch/acceptance tests.')


if __name__=='__main__':main()
