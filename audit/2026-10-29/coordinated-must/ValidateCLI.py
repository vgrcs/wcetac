import gzip, hashlib, json, pathlib, re, shutil, subprocess, time
root=pathlib.Path(__file__).resolve().parents[3]
base=pathlib.Path('/tmp/wcetac-v20-cli')
base.mkdir(parents=True, exist_ok=True)
binary=pathlib.Path('/tmp/wcetac-build/build/x86_64-linux/ghc-9.8.4/wcetac-1.0.0/x/wcetac/build/wcetac/wcetac')
results=[]
binary_sha256=hashlib.sha256(binary.read_bytes()).hexdigest()
def save():
 (base/'summary.json').write_text(json.dumps({'binary':str(binary),'binary_sha256':binary_sha256,'binary_unchanged':hashlib.sha256(binary.read_bytes()).hexdigest()==binary_sha256,'per_process_timeout_seconds':60,'results':results},indent=2)+'\n')
def run(name, directory, args, expected=0):
 start=time.monotonic()
 command=[str(binary)]+args
 try:
  p=subprocess.run(command,cwd=directory,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,timeout=60)
  code,output=p.returncode,p.stdout
 except subprocess.TimeoutExpired as e:
  code=124
  output=e.stdout or b''
  if isinstance(output,bytes): output=output.decode(errors='replace')
  output+='\nAUDIT TIMEOUT: 60 seconds\n'
 (base/(name+'.log')).write_text(output)
 row={'name':name,'arguments':args,'exit':code,'expected_exit':expected,'seconds':round(time.monotonic()-start,3),'pass':code==expected,'summary':[line.strip() for line in output.splitlines() if any(s in line for s in ['WCET=','CERTIFICATE','LOCAL CHECK','INVARIANT','UNKNOWN','TIMEOUT'])]}
 if '--certificate' in args and code==0:
  certificate=directory/args[args.index('--certificate')+1]
  payload=gzip.decompress(certificate.read_bytes())
  model=re.search(rb'wcetac-v[0-9]+:[a-zA-Z0-9:,=.\-]+',payload)
  row['certificate_model']=model.group().decode() if model else None
  row['pass']=row['pass'] and row['certificate_model'] is not None and row['certificate_model'].startswith('wcetac-v20:must-cache2:coordinated-fetch1:')
  row['certificate_bytes']=certificate.stat().st_size
 for key,value in re.findall(r'(checked\w+) = (\d+)',output): row.setdefault('local_stats',{})[key]=int(value)
 results.append(row)
 save()
 print(json.dumps(row),flush=True)
 return code
# Validate actual previous-version evidence without generating an old artifact.
for version,certificate in [('v18','/tmp/wcetac-v18-review/validation/direct5-local-tdm/fresh.bin'),('v19','/tmp/wcetac-v19-cli/direct5-local-tdm/fresh.bin')]:
 stale=base/(version+'-incompatibility'); stale.mkdir(exist_ok=True)
 shutil.copy2(root/'benchmarks/proof-audit/loop-bound/direct5.s',stale/'direct5.s')
 run(version+'-incompatibility',stale,['--datadir',str(stale),'--one-pass','--tdm','--flow-budget','1','--verify',certificate,'direct5'],expected=1)
for name,source in [('direct5',root/'benchmarks/proof-audit/loop-bound/direct5.s'),('control-boundary',root/'audit/2026-10-29/pipeline-correspondence/control-boundary.s')]:
 for mode in ['reference','local']:
  for arbiter in ['lr','tdm']:
   label=f'{name}-{mode}-{arbiter}'
   directory=base/label; directory.mkdir(exist_ok=True)
   shutil.copy2(source,directory/(name+'.s'))
   common=['--datadir',str(directory)]
   if mode=='local': common+=['--one-pass']
   common+=['--'+arbiter]
   code=run(label+'-produce',directory,common+['--certificate','fresh.bin',name])
   if code==0:
    consumer=common+(['--flow-budget','1'] if mode=='local' else [])
    run(label+'-check',directory,consumer+['--verify','fresh.bin',name])
