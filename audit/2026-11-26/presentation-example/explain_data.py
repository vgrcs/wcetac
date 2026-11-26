from pathlib import Path
import json,csv,copy,subprocess,os
from fractions import Fraction as Q
D=Path(__file__).resolve().parent; E=D/'example'; p=json.loads((E/'decoded.json').read_text());c=p['cert']
def seq(xs,f):return [len(xs)]+sum([f(x)for x in xs],[])
def val(v):return [v['pc']]+seq(v['registers'],list)+[v['zero'],v['signed'],v['unsigned']]
def task(t):return [t['serial'],t['address'],t['next_pc'],t['phase']]+seq(t['operands'],list)+seq(t['results'],lambda r:[r[0]]+list(r[1]))+seq(t['cache'],list)
def core(k):return seq(k['registers'],list)+[k['fetch_pc']]+sum([[s['tag']]+(task(s['task'])if s['tag']==2 else [])for s in k['slots']],[])+[k['next_issue'],k['next_request']]+seq(k['cache'],list)
def encode(p):
 c=p['cert'];g=c['flow'];w=c['lp'];o=p['header']+seq(p['program'],lambda x:[x])+seq(p['model'],lambda x:[x])+[c['entry']]
 o+=seq(c['annotations'],lambda a:val(a['value'])+core(a['core']))+seq(c['coverage'],lambda r:seq(r,lambda x:[-1 if x is None else x]))+seq(c['dimensions'],lambda r:seq(r,lambda x:[x]))+seq(c['projection'],lambda x:[x])
 o+=val(c['value_initial'])+seq(c['value_rows'],val)+[c['value_entry']]+seq(c['value_coverage'],lambda r:seq(r,lambda x:[-1 if x is None else x]))
 for k in ['sites','terms','offsets']:o+=seq(c[k],(lambda x:[x])if k=='sites' else list)
 o+=[c['upper']]+seq(c['ranks'],list)+[c['rank_cap']]+[g['vertices'],g['entry'],g['exit']]+seq(g['edges'],lambda e:[e['source'],e['target'],e['capacity'],e['cost']])
 for k in ['columns','primal','potential','lower','upper']:o+=seq(w[k],(lambda x:[x])if k=='columns' else list)
 return o+w['claimed']
assert encode(p)==list(map(int,(E/'lr.cert').read_text().split()))
rows=list(csv.DictReader((E/'recomputed-transitions.tsv').open(),delimiter='\t'));byedge={int(r['edge']):r for r in rows}
# Independent exact LP arithmetic, for transparency only; not the verified checker.
g=c['flow'];w=c['lp'];x=[None]*len(g['edges']);l=x.copy();u=x.copy()
for j,k in enumerate(w['columns']):x[k]=Q(*w['primal'][j]);l[k]=Q(*w['lower'][j]);u[k]=Q(*w['upper'][j])
pot=[Q(*r)for r in w['potential']]; balance=[Q(0)]*g['vertices'];primal=Q(0);dual=pot[g['entry']]-pot[g['exit']]
for i,e in enumerate(g['edges']):
 assert 0<=x[i]<=e['capacity'] and l[i]>=0 and u[i]>=0
 assert pot[e['source']]-pot[e['target']]-l[i]+u[i]==e['cost']
 balance[e['source']]+=x[i];balance[e['target']]-=x[i];primal+=e['cost']*x[i];dual+=e['capacity']*u[i]
assert balance==[Q(int(i==g['entry'])-int(i==g['exit']))for i in range(g['vertices'])]
assert primal==dual==Q(*w['claimed'])
(E/'lp-arithmetic.json').write_text(json.dumps({'primal':str(primal),'dual':str(dual),'claimed':str(Q(*w['claimed'])),'all_exact_checks':True},indent=2))
path=[];node=g['entry'];cost=0
while node!=g['exit']:
 candidates=[(i,e)for i,e in enumerate(g['edges'])if e['source']==node and x[i]>0];assert len(candidates)==1
 i,e=candidates[0];a=c['annotations'][node];r=byedge[i];cost+=e['cost'];path.append(dict(edge=i,source=node,target=e['target'],pc=a['value']['pc'],r0=a['value']['registers'][0],label=r['label'],charge=f"{r['charge_num']}/{r['charge_den']}",cost=e['cost'],accumulated=cost,covered_annotation=int(r['target'])));node=e['target']
(E/'selected-lp-path.json').write_text(json.dumps(path,indent=2))
with (E/'annotation-summary.tsv').open('w')as f:
 writer=csv.writer(f,delimiter='\t');writer.writerow(['id','pc','r0','fetch_pc','slot0','slot1','slot2','cache','coverage','edges','graph_vertex'])
 for i,a in enumerate(c['annotations']):
  def slot(s):return ['Ready','OldDone'][s['tag']] if s['tag']<2 else f"@{s['task']['address']}:{['MissFI','DI','EX','MEM'][s['task']['phase']]}"
  writer.writerow([i,a['value']['pc'],a['value']['registers'][0],a['core']['fetch_pc'],*[slot(s)for s in a['core']['slots']],a['core']['cache'],c['coverage'][i],c['dimensions'][i],c['projection'][i]])
# Mutations retain original witnesses; the CLI reports whole-consumer rejection.
checker=D/'runtime/wcetac-cfg-source-verify'
mutations={
 'understated-charge':lambda q:q['cert']['flow']['edges'][1].update(cost=1),
 'omitted-successor':lambda q:(q['cert']['coverage'][0].pop(),q['cert']['dimensions'][0].pop()),
 'wrong-edge-endpoint':lambda q:q['cert']['flow']['edges'][1].update(target=1),
 'wrong-covering-state':lambda q:q['cert']['coverage'][0].__setitem__(1,1),
 'understated-bound':lambda q:q['cert']['lp'].__setitem__('claimed',[33,1]),
 'understated-capacity':lambda q:q['cert']['flow']['edges'][1].update(capacity=0)}
results=[]
for name,mutate in mutations.items():
 q=copy.deepcopy(p);mutate(q);f=E/(name+'.cert');f.write_text(' '.join(map(str,encode(q)))+'\n')
 r=subprocess.run([str(checker),'--lr',str(E/'countdown.s'),str(E/'lr.model'),str(f)],capture_output=True,text=True,env={**os.environ,'PATH':'/nonexistent'})
 assert r.returncode!=0,(name,r.stdout)
 (E/(name+'.log')).write_text(r.stdout+r.stderr);results.append({'case':name,'exit':r.returncode,'output':r.stdout+r.stderr})
(E/'negative-results.json').write_text(json.dumps(results,indent=2))
print('nodes',len(c['annotations']),'path rounds',len(path),'sum',cost,'mutation outcomes',results)
