from pathlib import Path
import json,csv,subprocess
D=Path(__file__).resolve().parent;F=D/'figures';F.mkdir(exist_ok=True)
c=json.loads((D/'example/decoded.json').read_text())['cert'];rr=list(csv.DictReader((D/'example/recomputed-transitions.tsv').open(),delimiter='\t'));by={int(r['edge']):r for r in rr}
def emit(name,s):
 (F/(name+'.dot')).write_text(s)
 for ext in ['svg','pdf']:subprocess.run(['dot','-T'+ext,str(F/(name+'.dot')),'-o',str(F/(name+'.'+ext))],check=True)
style='node [shape=box,style="rounded,filled",fillcolor="#eef5fb",fontname="Helvetica"]; edge [fontname="Helvetica",fontsize=10];'
emit('cfg','digraph G {rankdir=LR;'+style+'p0[label="PC 0: SUB r0,r0,#1"];p4[label="PC 4: CMP r0,#0"];p8[label="PC 8: BGT 0"];p12[label="PC 12: declared exit"];p0->p4;p4->p8;p8->p0[label="greater"];p8->p12[label="otherwise"];}')
selected={0,1,2,5,6,13,14,19,23}
s='digraph G {rankdir=TB;'+style+'label="Actual timing-graph fragment (other edges omitted)";'
for i in sorted(selected):
 a=c['annotations'][i];k=a['core'];slots=[]
 for t in k['slots']:
  slots.append(['Ready','OldDone'][t['tag']]if t['tag']<2 else f"{t['task']['address']}:{['MissFI','DI','EX','MEM'][t['task']['phase']]}")
 s+=f'n{i}[label="A{i}: PC {a["value"]["pc"]}, r0={a["value"]["registers"][0][0]}\\nfetch={k["fetch_pc"]}; slots: {", ".join(slots)}"];'
for i,e in enumerate(c['flow']['edges']):
 if e['source']in selected and e['target']in selected:s+=f'n{e["source"]}->n{e["target"]}[label="e{i}: {by[i]["label"]}, cost {e["cost"]}"];'
s+='p0[label="CFG PC 0",fillcolor="#ffefbb"];p4[label="CFG PC 4",fillcolor="#ffefbb"];p0->p4[label="SUB retirement"];n0->p0[style=dashed,constraint=false];n19->p0[style=dashed,constraint=false];n23->p4[style=dashed,constraint=false];}'
emit('timing-fragment',s)
s='digraph G {rankdir=LR;'+style
for i,a in enumerate(c['annotations']):s+=f'n{i}[label="A{i} / PC {a["value"]["pc"]} / r0={a["value"]["registers"][0][0]}"];'
s+='n125[label="Graph exit 125",fillcolor="#ddffdd"];'
for i,e in enumerate(c['flow']['edges']):s+=f'n{e["source"]}->n{e["target"]}[label="e{i}:{by[i]["label"]}/{e["cost"]}"];'
emit('timing-full',s+'}')
