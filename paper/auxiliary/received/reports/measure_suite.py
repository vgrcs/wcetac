#!/usr/bin/env python3
"""Measure retained examples; not a scalability or cross-tool comparison."""
from pathlib import Path
import hashlib,json,os,platform,statistics,subprocess,tempfile,time
ROOT=Path(__file__).resolve().parent

def main():
    suite_path=ROOT/'examples/suite/results.json'
    suite=json.loads(suite_path.read_text())
    for path,digest in suite['executables'].items():
        assert hashlib.sha256(Path(path).read_bytes()).hexdigest()==digest,path
    records=[]
    with tempfile.TemporaryDirectory(prefix='wcet-paper-measure-') as td:
        temp=Path(td)
        def run(command,consumer):
            stats=temp/'usage.txt'
            before=time.perf_counter_ns()
            p=subprocess.run(['/usr/bin/time','-f','%M %U %S','-o',str(stats),*command],
                capture_output=True,text=True,timeout=120,
                env=dict(os.environ,PATH='/nonexistent') if consumer else None)
            elapsed=(time.perf_counter_ns()-before)/1e6
            assert p.returncode==0,(command,p.stdout,p.stderr)
            rss,user,system=stats.read_text().split()
            return dict(wall_ms=elapsed,max_rss_kib=int(rss),user_s=float(user),system_s=float(system),
                        stdout=p.stdout,stderr=p.stderr)
        for case in suite['cases']:
            producer=case['producer']['command'].copy()
            producer[-2]=str(temp/'proposed.cert')
            checker=case['checker']['command'].copy()
            checker.remove('--statistics')
            checker[-1]=producer[-2]
            samples=[]
            for iteration in range(8):
                prod=run(producer,False)
                checked=run(checker,True)
                assert f"ACCEPTED_BOUND={case['bound']}" in checked['stdout']
                if iteration:
                    samples.append(dict(producer=prod,checker=checked,
                        certificate_sha256=hashlib.sha256(Path(producer[-2]).read_bytes()).hexdigest(),
                        certificate_bytes=Path(producer[-2]).stat().st_size))
            result=dict(program=case['program'],profile=case['profile'],bound=case['bound'],samples=samples)
            for component in ('producer','checker'):
                walls=[s[component]['wall_ms'] for s in samples]
                result[component]=dict(median_ms=statistics.median(walls),min_ms=min(walls),max_ms=max(walls),
                    max_rss_kib=max(s[component]['max_rss_kib'] for s in samples))
            records.append(result)
            print(case['program'],case['profile'],round(result['producer']['median_ms'],2),round(result['checker']['median_ms'],2),flush=True)
    cpu=next((l.split(':',1)[1].strip() for l in Path('/proc/cpuinfo').read_text().splitlines() if l.startswith('model name')),'unknown')
    report=dict(protocol='one warm-up then seven measured producer/checker pairs per case; fixed order; no affinity or frequency control',
        measurement='Python monotonic wall clock includes GNU time wrapper, process startup and I/O; GNU time maximum RSS is not aggregate concurrent process memory',
        checker='statistics disabled; PATH=/nonexistent; every fresh certificate accepted',
        platform=platform.platform(),cpu=cpu,logical_cpus=os.cpu_count(),
        suite_sha256=hashlib.sha256(suite_path.read_bytes()).hexdigest(),executables=suite['executables'],cases=records)
    (ROOT/'examples/suite/measurements.json').write_text(json.dumps(report,indent=2)+'\n')
    rows=[]
    for c in records:
        rows.append(f"{c['program']} ({c['profile']}) & {c['producer']['median_ms']:.2f} & {c['checker']['median_ms']:.2f} & {c['checker']['max_rss_kib']}\\\\")
    (ROOT/'shared/measurement-table.tex').write_text('''\\begin{center}
\\begin{tabular}{lrrr}
\\toprule Case & Producer (ms) & Checker (ms) & Checker RSS (KiB)\\\\
\\midrule
'''+ '\n'.join(rows)+'''
\\bottomrule
\\end{tabular}
\\end{center}
''')
if __name__=='__main__': main()
