from pathlib import Path
import hashlib,json,zipfile
R=Path(__file__).resolve().parents[3]; D=Path(__file__).resolve().parent
reports=R/'paper/auxiliary/received/reports'
guide='''WCETAC reports-only archive — corrected review guide, 26 November 2026

SCOPE: historical report sources, PDFs and recorded examples. This is NOT the
complete proof/source/evidence package and NOT the current journal release.

Included paths, relative to this archive's root:
- reports/00-alignment.tex and reports/01-architecture.tex through
  reports/06-lr-service.tex: alignment plus six reports.
- build/00-alignment.pdf through build/06-lr-service.pdf: corresponding PDFs.
- manuscript/multicore-revision.tex and build/multicore-revision.pdf:
  historical integrated draft, superseded by the current journal.
- shared/: common notation, bibliography and example/measurement tables.
- examples/countdown/ and examples/suite/: historical source/model inputs,
  certificates, results and measurements.
- build/build-validation.json and build/locator-audit.json: historical document
  and locator checks. These are not a fresh Rocq kernel replay.
- Python scripts: historical build/reproduction helpers. Some require the full
  checkout, independently built executables or external tools. Inclusion of a
  script does not mean this reports-only archive supplies those dependencies.
- historical-guides/: original delivery/readme/review instructions, preserved
  only as provenance. Their larger-package inventory is not this ZIP's content.
- MANIFEST.json and verify_bundle.py: current transport-integrity checks.

NOT INCLUDED: formal/ proof development, kernel/assumption audit directories,
consumer executables, extracted runtime sources, thesis/original paper projects,
or the current 61-page journal. Do not infer their presence from an old guide.

Read build/00-alignment.pdf for historical organization, then select reports
by topic. TR2 and TR6 are useful bases for focused updates; the other reports
mostly overlap with the newer journal or companion notes. Historical status,
module counts, result bounds and theorem locators require checkpoint-specific
interpretation. In particular 37 and 34 belong to different LR examples.

Review claims against the separate complete source-and-evidence release when
available; otherwise identify them as recorded claims, not independently
kernel-checked facts. The files in this archive alone cannot close a proof audit.

Run python3 verify_bundle.py to verify all payload hashes. This verifies archive
identity, not mathematical validity or the freshness of historical records.
'''
(D/'REPORTS-REVIEW-GUIDE.txt').write_text(guide)
verify='''from pathlib import Path
import hashlib,json
root=Path(__file__).resolve().parent
for n,m in json.loads((root/'MANIFEST.json').read_text())['files'].items():
 p=root/n
 assert p.is_file(),n
 b=p.read_bytes()
 assert len(b)==m['bytes'] and hashlib.sha256(b).hexdigest()==m['sha256'],n
print('All payload hashes verified')
'''
def package(name,files):
 files=dict(files); files['verify_bundle.py']=verify.encode()
 manifest={n:{'bytes':len(b),'sha256':hashlib.sha256(b).hexdigest()} for n,b in sorted(files.items())}
 files['MANIFEST.json']=(json.dumps({'files':manifest},indent=2)+'\n').encode()
 out=R/'review-bundles'/name
 with zipfile.ZipFile(out,'w',zipfile.ZIP_DEFLATED) as z:
  for n,b in sorted(files.items()):
   info=zipfile.ZipInfo(out.stem+'/'+n);info.compress_type=zipfile.ZIP_DEFLATED
   info.external_attr=(0o100755 if n.endswith(('wcetac-cfg-producer','wcetac-cfg-source-verify','runtime/inspect')) else 0o100644)<<16
   z.writestr(info,b)
 with zipfile.ZipFile(out) as z:
  assert z.testzip() is None
  for n,m in manifest.items():assert hashlib.sha256(z.read(out.stem+'/'+n)).hexdigest()==m['sha256']
 out.with_suffix('.zip.sha256').write_text(hashlib.sha256(out.read_bytes()).hexdigest()+'  '+out.name+'\n')
 return {'archive':name,'payloads':len(manifest),'bytes':out.stat().st_size}
files={}
for p in reports.rglob('*'):
 if p.is_file():
  n=p.relative_to(reports).as_posix()
  if n in ['README.txt','REVIEW-GUIDE.txt','REVIEW-PROMPT.txt','DELIVERY.txt']:n='historical-guides/'+n
  files[n]=p.read_bytes()
files['REVIEW-GUIDE.txt']=guide.encode();files['README.txt']=b'Read REVIEW-GUIDE.txt. This is a corrected reports-only historical archive.\n'
files['REVIEW-PROMPT.txt']=b'Review only the actual contents and their historical scope. Do not treat missing proof files or recorded validations as independently checked evidence. See REVIEW-GUIDE.txt.\n'
results=[package('wcetac-reports-historical-corrected-guide-2026-11-26.zip',files)]
# Reader-facing companion collection: independently usable primary notes and example.
files={}
notes=R/'paper/auxiliary/received/notes'
for folder in ['01-fixpoint-calculation-validation-v1.2','02-capacitated-network-flows-v1.1']:
 for p in (notes/folder).rglob('*'):
  if p.is_file(): files['companions/'+p.relative_to(notes).as_posix()]=p.read_bytes()
for folder,pdf in [('01-fixpoint-calculation-validation-v1.2','fixpoint-calculation-validation.pdf'),('02-capacitated-network-flows-v1.1','capacitated-flows.pdf')]:
 files['companions/'+folder+'/'+pdf]=(R/'paper/auxiliary/selected'/pdf).read_bytes()
example=R/'audit/2026-11-26/presentation-example'
for p in example.rglob('*'):
 if p.is_file() and p.suffix not in ['.aux','.out','.o','.cmx','.cmi','.pyc'] and '__pycache__' not in p.parts:
  files['worked-example/'+p.relative_to(example).as_posix()]=p.read_bytes()
files['SELECTION-AND-QUALIFICATIONS.txt']=(R/'paper/auxiliary/READING-GUIDE.txt').read_bytes()
for p in (R/'audit/2026-11-26/auxiliary-evaluation').iterdir():
 if p.is_file():files['document-validation/'+p.name]=p.read_bytes()
files['START-HERE.txt']=b'''WCETAC selected auxiliaries, 26 November 2026

Reading order:
1. worked-example/WALKTHROUGH.pdf and SOURCE-MAP.md: producer, annotations,
   graph, independent checker, path-specific LR charges and exact LP witnesses.
2. companions/01-fixpoint-calculation-validation-v1.2/
   fixpoint-calculation-validation.pdf: domain and invariant foundations.
3. companions/02-capacitated-network-flows-v1.1/capacitated-flows.pdf:
   standalone flow/duality/integrality mathematics.

Read SELECTION-AND-QUALIFICATIONS.txt before treating a note as an implementation
specification. The fixpoint note's upper-clock extension and mathematical
iteration schemes are not the normalized CFG evidence layout or a literal
specification of every producer. Its checkpoint status is historical.
The flow note uses D for the journal's incidence A. Its mathematics does not
itself prove execution-to-flow coverage or exact concrete WCET. Its optional
conversation transcript is historical, not required mathematical reading.
Current mechanized claims belong to the journal and exact Rocq declarations.

The received note source/provenance remains unchanged. Freshly rebuilt PDFs
and document validation logs are included. Historical build records keep their
original dates. The worked example contains its existing runtime copies and
reproduction instructions; those do not substitute for full proof sources.

This is a READER SUPPLEMENT. It intentionally does not include the complete
formal development, kernel dependency closure or the journal itself. A full
proof audit needs the separate source-and-evidence release. No fresh Rocq
kernel run is claimed. No historical report's larger-package inventory applies.
Run python3 verify_bundle.py to verify transport hashes.
'''
results.append(package('wcetac-selected-auxiliary-material-2026-11-26.zip',files))
(D/'packaging-results.json').write_text(json.dumps(results,indent=2)+'\n');print(json.dumps(results,indent=2))
