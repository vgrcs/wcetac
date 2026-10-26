"""Archive count/oracle evidence from a probe linked to the final library."""
import argparse, datetime, hashlib, importlib.util, json, re, subprocess, tempfile, time
from pathlib import Path

def sha(path): return hashlib.sha256(path.read_bytes()).hexdigest()
def main():
 p=argparse.ArgumentParser(description=__doc__); p.add_argument('--probe',required=True); a=p.parse_args()
 repo=Path('/home/victorr/Workspace/WcetAI/wcetac'); archive=repo/'audit/2026-10-26/soundness-repair'
 cli=json.loads((archive/'cli-provenance.json').read_text())
 probe=Path(a.probe).resolve(); work=Path(tempfile.mkdtemp(prefix='wcetac-soundness-counts-',dir='/tmp'))
 oracle=repo/'benchmarks/proof-audit/loop-bound/concrete_counts.py'
 spec=importlib.util.spec_from_file_location('wcetac_count_oracle',oracle); module=importlib.util.module_from_spec(spec); spec.loader.exec_module(module)
 old=json.loads((repo/'audit/2026-10-25/memory-repair/oracle-results.json').read_text())
 manual=next(row for row in old if row['source']=='data/mainwhile.s')
 comparisons=[]; oracle_rows=[]; runs=[]
 for fixture in ['direct5','indirect5','branching5','nested3x2','memory5','mainwhile']:
  source=repo/cli['inputs'][fixture]['repository_path']; source_hash=sha(source)
  assert source_hash==cli['inputs'][fixture]['sha256']
  command=[str(probe),str(source),'+RTS','-M1024m','-RTS']; started=time.monotonic()
  result=subprocess.run(command,cwd=work,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,timeout=30)
  log=archive/(fixture+'-counts.log'); log.write_text(result.stdout)
  runs.append({'fixture':fixture,'command':command,'working_directory':str(work),'returncode':result.returncode,
               'seconds':round(time.monotonic()-started,4),'input_sha256':source_hash,'log':log.name,'log_sha256':sha(log)})
  if result.returncode != 0: raise SystemExit(f'{fixture}: count probe failed: {log}')
  section=result.stdout.split('\ncounts\n',1)[1].split('\nnodes ',1)[0]
  actual={(int(x),int(y)):int(n) for x,y,n in re.findall(r'\(\((-?\d+),(-?\d+)\),(-?\d+) times\)',section)}
  assert actual and all(n>=0 for n in actual.values())
  if fixture=='mainwhile':
   assert source_hash==manual['source_sha256']
   expected={tuple(row['edge']):row['count'] for row in manual['expected_counts']}
   provenance=manual['expected_count_provenance']+'; unchanged source and expected vector carried from audit/2026-10-25/memory-repair/oracle-results.json'
  else:
   expected=dict(module.concrete_counts(source.read_text()))
   provenance='fresh independent concrete_counts.py singleton interpreter execution'
  under=[{'edge':list(edge),'concrete':n,'reported':actual.get(edge)} for edge,n in sorted(expected.items()) if actual.get(edge,0)<n]
  positive={edge:n for edge,n in actual.items() if n>0}
  comparisons.append({'fixture':fixture,'graph':'original','counts_log':log.name,'positive_maps_equal':positive==expected,'undercounts':under})
  oracle_rows.append({'source':str(source.relative_to(repo)),'source_sha256':source_hash,
                      'expected_count_provenance':provenance,
                      'expected_counts':[{'edge':list(edge),'count':n} for edge,n in sorted(expected.items())],
                      'undercounts':under})
 (archive/'count-comparisons.json').write_text(json.dumps(comparisons,indent=2)+'\n')
 (archive/'oracle-results.json').write_text(json.dumps(oracle_rows,indent=2)+'\n')
 changed=[path for path,digest in cli['production_source_sha256'].items() if sha(repo/path)!=digest]
 provenance={'created_utc':datetime.datetime.now(datetime.timezone.utc).isoformat(),'model_id':cli['model_id'],
             'probe_binary':str(probe),'probe_binary_sha256':sha(probe),
             'probe_source':'benchmarks/proof-audit/loop-bound/AnalyzeLoopBounds.hs',
             'probe_source_sha256':sha(repo/'benchmarks/proof-audit/loop-bound/AnalyzeLoopBounds.hs'),
             'oracle_source_sha256':sha(oracle),'runner_sha256':sha(Path(__file__)),
             'runs':runs,'source_changes_since_cli':changed,
             'note':'Probe linked to final locally built wcetac library; five concrete execution oracles and one explicitly carried manual call/return trace. These finite cases are not a whole-analyzer proof.'}
 (archive/'count-provenance.json').write_text(json.dumps(provenance,indent=2)+'\n')
 print(json.dumps({'comparisons':comparisons,'source_changes_since_cli':changed},indent=2))
 raise SystemExit(0 if all(row['positive_maps_equal'] and not row['undercounts'] for row in comparisons) and not changed else 1)
if __name__=='__main__': main()
