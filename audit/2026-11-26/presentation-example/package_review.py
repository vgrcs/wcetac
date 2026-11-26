from pathlib import Path
import zipfile,json,hashlib
ROOT=Path(__file__).resolve().parents[3];D=Path(__file__).resolve().parent
base=ROOT/'review-bundles/wcetac-proof-chain-closure-review-2026-11-25.zip'
out=ROOT/'review-bundles/wcetac-cfg-timing-presentation-review-2026-11-26.zip';prefix=out.stem+'/'
files={}
with zipfile.ZipFile(base)as z:
 for name in z.namelist():
  if name.endswith('/'):continue
  rel=name.split('/',1)[1]
  if rel=='MANIFEST.json':continue
  if rel in ['START-HERE.md','REVIEW-PROMPT.md']:rel='prior-closure-reading/'+rel
  files[rel]=z.read(name)
for folder in [D,ROOT/'audit/2026-11-26/foundations-review']:
 for p in folder.rglob('*'):
  if p.is_file() and p.suffix not in ['.o','.cmi','.cmx','.aux','.out','.pyc'] and '__pycache__' not in p.parts:
   files[str(p.relative_to(ROOT))]=p.read_bytes()
for ext in ['md','tex','pdf']:
 p=Path('/home/victorr/Downloads')/('WCETAC-operational-semantics-mathematical-foundations-2026-11-25.'+ext)
 files['reference-foundations/'+p.name]=p.read_bytes()
files['START-HERE.md']=b'''# CFG / timing-graph presentation review

Read these in order:

1. audit/2026-11-26/presentation-example/WALKTHROUGH.pdf (or .md): actual
   producer and consumer example, CFG/timing figures, certificate and LR accounting.
2. audit/2026-11-26/presentation-example/PRESENTATION-DECISION.pdf (or .md):
   recommended paper structure and requirements for complete readable proofs.
3. audit/2026-11-26/foundations-review/REVIEW.md: concrete corrections to the
   independently reconstructed operational-semantics document.
4. audit/2026-11-26/presentation-example/SOURCE-MAP.md and example/: full
   certificate, decoded states, regenerated labels, exact LP witness/path and logs.
5. audit/2026-11-25/closure/: previous source-level closure audit, exact theorem
   statements and kernel/assumption logs. Full formal/ proof and runtime sources
   and the authoritative paper/ journal sources are included, not just reports.

The supplied alternative foundations draft is unchanged in reference-foundations/.
The previous closure package's payload is expanded here; no nested ZIP is needed
for its source/evidence (the historical original manuscript ZIP is retained).

Fresh result: LR profile with Theta=1/2, rho=1, s=1, initial r0=3; 125 annotation
entries, 128 edges; Accepted 34/1; six negative packets rejected. The model differs
from the older 37/1 example. No fresh proof build is claimed for this run.

Review question: How should the paper present the existing proved machine and
certificate argument readably, with complete hypotheses and proofs, without
inventing a new semantics? Use REVIEW-PROMPT.md. A complete journal rewrite is
not claimed to be finished by the example or the proposed outline.

Manifest hashes every payload except itself; run verify_bundle.py after extraction.
Native binaries under the example runtime are Linux-specific convenience copies;
source and rebuild commands are supplied. Original absolute paths in old logs
are provenance, not required external review files.
'''
files['REVIEW-PROMPT.md']=b'''Review the enclosed actual worked example and recommend the journal presentation.

We require fidelity to the implemented and proved model, readable mathematics,
complete assumptions and uncompressed proofs without hidden cases or gaps.
We do not want to reopen proof development merely to introduce a different SOS.

First distinguish source CFG, architectural value rows, normalized paired
pipeline annotations, and the timing graph. Trace the producer's worklist,
coverage references, graph construction and GLPK proposal separately from
consumer successor recomputation, inclusion, graph/charge/count/LP checks.
Use the real example data; do not substitute imaginary instruction-constant
costs or a one-to-one mapping of CFG edges to timing edges. Explain why the
abstract cold-entry row admits hit and miss and why that is overapproximation.
Explain path-specific LR clock/envelope domination and integer cost rounding.

Then compare the closure-audit baseline with the supplied foundations draft and
its corrections. Recommend a demonstrative, source-faithful section structure.
Identify exactly which mathematics belongs in the main text versus complete
appendices, with declarations backing each claim. Distinguish missing exposition
from genuinely missing proved implications; do not label every hypothetical
independent-semantics refinement a blocker for the already declared model.

Check the fresh example and its proof claims. Return factual corrections, an
agreed vocabulary/diagram, proposed outline, and a proof-writing checklist.
State what you independently inspected versus trusted from existing logs.
The desired outcome is a writing plan, not new proofs, new profiles, or hardware
claims. Neither 34/1 nor any graph optimum is claimed to be exact concrete WCET.
'''
manifest={n:{'bytes':len(b),'sha256':hashlib.sha256(b).hexdigest()}for n,b in sorted(files.items())}
files['MANIFEST.json']=(json.dumps({'files':manifest},indent=2)+'\n').encode()
with zipfile.ZipFile(out,'w',zipfile.ZIP_DEFLATED,compresslevel=9)as z:
 for n,b in sorted(files.items()):
  info=zipfile.ZipInfo(prefix+n);info.compress_type=zipfile.ZIP_DEFLATED
  info.external_attr=(0o100755 if n.endswith(('wcetac-cfg-producer','wcetac-cfg-source-verify','runtime/inspect'))else 0o100644)<<16
  z.writestr(info,b)
with zipfile.ZipFile(out)as z:
 assert z.testzip()is None
 for n,m in manifest.items():assert hashlib.sha256(z.read(prefix+n)).hexdigest()==m['sha256']
required=['formal/theories/CfgRoundRobinExistence.v','audit/2026-11-26/presentation-example/WALKTHROUGH.pdf','audit/2026-11-26/presentation-example/example/lr.cert','audit/2026-11-25/closure/acceptance/kernel.log']
assert all(x in files for x in required)
digest=hashlib.sha256(out.read_bytes()).hexdigest();out.with_suffix('.zip.sha256').write_text(digest+'  '+out.name+'\n')
print(json.dumps({'archive':str(out),'files':len(files),'bytes':out.stat().st_size,'sha256':digest,'integrity':'passed'},indent=2))
