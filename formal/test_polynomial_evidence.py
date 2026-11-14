#!/usr/bin/env python3
"""Independent file consumer tests, including semantic and transport mutations."""
from pathlib import Path
import os
import subprocess
import sys
import tempfile
producer, verifier, solver, mutator = map(str, sys.argv[1:])
source_text = 'outer:;add r1,r2,#0;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer'
options = ['--initial','0','1','3','--initial','2','1','5','--termination']
checks = 0
with tempfile.TemporaryDirectory() as directory:
    root = Path(directory)
    source = root/'program.s'
    cert = root/'evidence.txt'
    source.write_text(source_text)
    generated = subprocess.run([producer,str(source),'4',*options,'--solver',solver,'--export',str(cert)],
                               capture_output=True,text=True,timeout=30,check=True)
    assert 'BOUND=15' in generated.stdout
    original = cert.read_text()
    def verify(name, data=original, expected='InvalidEvidence', args=options, source_override=None):
        global checks
        cert.write_text(data)
        source.write_text(source_text if source_override is None else source_override)
        # No Python or GLPK subprocess is reachable through PATH in this consumer.
        result = subprocess.run([verifier,str(source),str(cert),'4',*args],
                                env={**os.environ,'PATH':'/nonexistent'},
                                capture_output=True,text=True,timeout=30)
        fields = dict(l.split('=',1) for l in result.stdout.splitlines() if '=' in l)
        assert fields.get('RESULT') == expected, (name,result.stdout,result.stderr)
        assert result.returncode == (0 if expected in ('TerminatingCountBound','PrefixCountBound') else 2), name
        if expected in ('TerminatingCountBound','PrefixCountBound'): assert fields['BOUND']=='15'
        print('PASS:',name)
        checks += 1
        return fields
    base = verify('independent process without solver',expected='TerminatingCountBound')
    assert base['LOOKUP_MODE']=='dense' and base['COVERAGE_MODE']=='indexed' and base['COVERAGE_ROW_VISITS']=='26'
    verify('reference agrees',expected='TerminatingCountBound',args=[*options,'--reference'])
    verify('understated bound',original.replace('UPPER\n15\n','UPPER\n14\n'))
    verify('wrong profile',original.replace('word32-ordering-polynomial-v1','other-model'))
    verify('wrong version',original.replace('EVIDENCE-2','EVIDENCE-99'))
    verify('truncated evidence',original[:len(original)//2])
    verify('trailing tokens',original+'unexpected\n')
    verify('mismatched source',source_override=source_text+';add r4,r4,#0')
    verify('mismatched initial assumption',args=['--initial','0','1','4','--initial','2','1','5','--termination'])
    verify('mismatched initial flag',args=[*options,'--zero-flag','0'])
    verify('mismatched termination request',args=options[:-1])
    verify('invalid polynomial register',original.replace('\nR\n0\n','\nR\n15\n',1))
    verify('malformed polynomial tag',original.replace('\nR\n','\nBOGUS\n',1))
    verify('negative upper',original.replace('UPPER\n15\n','UPPER\n-1\n'))
    verify('integer budget',original.replace('UPPER\n15\n','UPPER\n'+'1'*10001+'\n'),expected='Unknown')
    for kind in ['roundtrip','rows','forms','witnesses','ranks','identity','negative-weight','alternative','legacy','duplicates','coverage-outside','coverage-wrap','coverage-omit','coverage-none','coverage-extra','entry-outside','cubic-zero','duplicate-forms','duplicate-ranks','table-negative','table-outside','table-wrap','witness-bucket']:
        cert.write_text(original)
        changed = root/'changed.txt'
        subprocess.run([mutator,str(cert),str(changed),kind],check=True)
        fields = verify('semantic '+kind, changed.read_text(),
               expected='TerminatingCountBound' if kind in ('roundtrip','legacy','duplicates','duplicate-forms','duplicate-ranks') else ('Unknown' if kind=='cubic-zero' else 'InvalidEvidence'))
        if kind=='duplicates':
            assert int(fields['COVERAGE_ROW_VISITS']) == 10*int(base['COVERAGE_ROW_VISITS'])
            assert int(fields['COVERAGE_EDGE_VISITS']) == 10*int(base['COVERAGE_EDGE_VISITS'])
        if kind=='cubic-zero': verify('general reference preserves cubic evidence',changed.read_text(),expected='TerminatingCountBound',args=[*options,'--reference'])
        if kind=='legacy': assert fields['COVERAGE_MODE']=='reference'
    source.write_text(source_text)
    subprocess.run([producer,str(source),'4',*options[:-1],'--solver',solver,'--export',str(cert)],
                   capture_output=True,text=True,timeout=30,check=True)
    prefix = cert.read_text()
    verify('count-only replay without progress',prefix,expected='PrefixCountBound',args=options[:-1])
    verify('cannot upgrade prefix evidence to termination',prefix)
print(f'{checks} polynomial evidence tests passed')
