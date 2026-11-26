"""Decode the WCETAC CFG/LR bound packet using layouts in
LRBoundWire.v, CfgBoundWire.v, CfgCertificateWire.v and CollectingCertificateWire.v.
This independent Python decoding provides a readable audit excerpt, not formal validation.
"""
from pathlib import Path
from hashlib import sha256
import json, sys

class Reader:
    def __init__(self,tokens): self.a=tokens; self.i=0
    def integer(self):
        x=self.a[self.i]; self.i+=1; return x
    def nat(self):
        x=self.integer(); assert x>=0,(self.i,x); return x
    def size(self):
        n=self.nat(); assert n<=len(self.a)-self.i,(self.i,n); return n
    def seq(self,fun): return [fun() for _ in range(self.size())]
    def signed_interval(self): return (self.integer(),self.integer())
    def option_nat(self):
        x=self.integer(); assert x>=-1; return None if x==-1 else x
    def rational(self):
        x,y=self.integer(),self.integer(); assert y>0; return [x,y]
    def value(self): return {'pc':self.integer(),'registers':self.seq(self.signed_interval),'zero':self.integer(),'signed':self.integer(),'unsigned':self.integer()}
    def cache_entry(self): return [self.integer(),self.nat()]
    def result(self): return [self.integer(),self.signed_interval()]
    def task(self):
        return {'serial':self.nat(),'address':self.integer(),'next_pc':self.integer(),'phase':self.nat(),'operands':self.seq(self.signed_interval),'results':self.seq(self.result),'cache':self.seq(self.cache_entry)}
    def slot(self):
        tag=self.integer(); assert tag in (0,1,2); return {'tag':tag,'task':self.task() if tag==2 else None}
    def core(self): return {'registers':self.seq(self.signed_interval),'fetch_pc':self.integer(),'slots':[self.slot() for _ in range(3)],'next_issue':self.nat(),'next_request':self.nat(),'cache':self.seq(self.cache_entry)}
    def annotation(self): return {'value':self.value(),'core':self.core()}
    def flow_edge(self): return {'source':self.nat(),'target':self.nat(),'capacity':self.integer(),'cost':self.integer()}
    def flow_graph(self): return {'vertices':self.nat(),'entry':self.nat(),'exit':self.nat(),'edges':self.seq(self.flow_edge)}
    def flow_witness(self):
        return {'columns':self.seq(self.nat),'primal':self.seq(self.rational),'potential':self.seq(self.rational),'lower':self.seq(self.rational),'upper':self.seq(self.rational),'claimed':self.rational()}
    def certificate(self):
        return {'entry':self.nat(), 'annotations':self.seq(self.annotation), 'coverage':self.seq(lambda:self.seq(self.option_nat)), 'dimensions':self.seq(lambda:self.seq(self.nat)), 'projection':self.seq(self.nat), 'value_initial':self.value(), 'value_rows':self.seq(self.value), 'value_entry':self.nat(), 'value_coverage':self.seq(lambda:self.seq(self.option_nat)), 'sites':self.seq(self.integer), 'terms':self.seq(lambda:(self.integer(),self.integer())), 'offsets':self.seq(lambda:(self.integer(),self.integer())), 'upper':self.integer(), 'ranks':self.seq(lambda:(self.integer(),self.integer())), 'rank_cap':self.integer(), 'flow':self.flow_graph(), 'lp':self.flow_witness()}

def main(file,out):
    bs=Path(file).read_bytes(); tokens=list(map(int,bs.split())); r=Reader(tokens)
    h=[r.integer() for _ in range(4)]; assert h==[57434343,3,4,-2],h
    pkt={'header':h,'program':r.seq(r.integer),'model':r.seq(r.integer)}
    pkt['cert']=r.certificate(); assert r.i==len(tokens),(r.i,len(tokens))
    c=pkt['cert']; e=c['entry']; assert len(c['annotations'])==len(c['coverage'])==len(c['dimensions'])==len(c['projection']); assert len(c['flow']['edges'])==sum(map(len,c['dimensions']))
    print('tokens',len(tokens),'sha256',sha256(bs).hexdigest(),'entry',e,'annotations',len(c['annotations']),'edges',len(c['flow']['edges']))
    print('witness',c['lp']['claimed'],'count upper',c['upper'],'rank cap',c['rank_cap'],'flow entry/exit',c['flow']['entry'],c['flow']['exit'])
    print('entry row:',c['annotations'][e]); print('entry coverage refs',c['coverage'][e], 'dim refs',c['dimensions'][e], 'project',c['projection'][e]); print('entry edges:',[c['flow']['edges'][j] for j in c['dimensions'][e]])
    print('first 5 rows:')
    for j in range(5):
        a=c['annotations'][j]; print(j,'v.pc',a['value']['pc'],'fetch pc',a['core']['fetch_pc'],'issue',a['core']['next_issue'],'request',a['core']['next_request'],'cache',a['core']['cache'],'slot-tags',[v['tag'] for v in a['core']['slots']], 'refs',c['coverage'][j],'dim',c['dimensions'][j], 'edges',[c['flow']['edges'][x] for x in c['dimensions'][j]])
    print('first candidates with branch or request cost>1:')
    for j in range(len(c['annotations'])):
        edges=[c['flow']['edges'][k] for k in c['dimensions'][j]]
        if len(edges)>1 or (edges and any(x['cost']>1 for x in edges)):
            a=c['annotations'][j]; print(j, 'pc',a['value']['pc'],'fetch',a['core']['fetch_pc'],'refs',c['coverage'][j],'dims',c['dimensions'][j], 'edges',edges,'slots',[v['tag'] for v in a['core']['slots']]);
            if j>20: break
    p=Path(out); p.write_text(json.dumps(pkt,indent=2)); print('wrote',p)
if __name__=='__main__':main(sys.argv[1],sys.argv[2])
