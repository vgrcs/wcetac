"""Reproduce arithmetic and cross-table consistency for the 26 Nov evidence.

This verifies numeric certificate data, not soundness of a Rocq theorem,
nor the extracted transfer semantics itself.
"""
from fractions import Fraction as Q
from pathlib import Path
import json, csv
R=Path(__file__).resolve().parent
j=json.loads((R/'decoded.json').read_text())
cert=j['cert']; G=cert['flow']; lp=cert['lp']; E=G['edges']; N=G['vertices']
q=lambda v:Q(*v)
assert len(cert['annotations'])==125
assert len(cert['value_rows'])==5
assert N==126 and G['entry']==0 and G['exit']==125 and len(E)==128
assert len(cert['coverage'])==len(cert['dimensions'])==len(cert['projection'])==125
assert cert['coverage'][0]==[1,2] and cert['dimensions'][0]==[0,1]
assert E[0]=={'source':0,'target':1,'capacity':59,'cost':1}
assert E[1]=={'source':0,'target':2,'capacity':59,'cost':2}
assert all(e['capacity']==59 for e in E)
assert len(lp['columns'])==len(lp['primal'])==len(lp['lower'])==len(lp['upper'])==len(E)
assert sorted(lp['columns'])==list(range(len(E)))
assert len(lp['potential'])==N
x=[q(lp['primal'][lp['columns'][i]]) for i in range(len(E))]
p=[q(v) for v in lp['potential']]
l=[q(v) for v in lp['lower']]
u=[q(v) for v in lp['upper']]
for i,e in enumerate(E):
 assert 0<=x[i]<=e['capacity'],('primal box',i)
 assert 0<=l[i] and 0<=u[i],('dual signs',i)
 assert p[e['source']]-p[e['target']]-l[i]+u[i]==e['cost'],('dual equality',i)
for v in range(N):
 balance=sum((x[i] if e['source']==v else Q(0))-(x[i] if e['target']==v else Q(0)) for i,e in enumerate(E))
 demand=int(v==G['entry'])-int(v==G['exit'])
 assert balance==demand,('balance',v,balance,demand)
primal=sum(x[i]*e['cost'] for i,e in enumerate(E))
dual=p[G['entry']]-p[G['exit']]+sum(u[i]*e['capacity'] for i,e in enumerate(E))
assert primal==dual==q(lp['claimed'])==Q(34)
path=json.loads((R/'selected-lp-path.json').read_text())
assert len(path)==31 and path[0]['source']==G['entry'] and path[-1]['target']==G['exit']
assert all(a['target']==b['source'] for a,b in zip(path,path[1:]))
assert sum(E[x['edge']]['cost'] for x in path)==34
assert {i for i,v in enumerate(x) if v>0}=={v['edge'] for v in path}
assert sum(1 for v in path if v['cost']==2)==3
rows=list(csv.DictReader((R/'recomputed-transitions.tsv').open(),delimiter='\t'))
assert len(rows)==len(E)==128
for row in rows:
 i=int(row['source']); h=int(row['ordinal']); target=int(row['target']); d=int(row['edge'])
 assert row['inclusion']=='true'
 assert cert['coverage'][i][h]==target
 assert cert['dimensions'][i][h]==d
 assert E[d]['source']==cert['projection'][i]
 assert E[d]['target']==cert['projection'][target]
 assert E[d]['cost']==int(row['cost'])
 assert Q(E[d]['cost'])>=Q(int(row['charge_num']),int(row['charge_den']))
print('EXAMPLE DATA VERIFIED: 5 value, 125 paired, 128 timing edges, 126 vertices;')
print('Exact primal/dual optimum: 34; 31-edge path; 128 recomputed rows match packet.')
print('Limit: this is numeric/data consistency, not formal kernel or machine-soundness replay.')
