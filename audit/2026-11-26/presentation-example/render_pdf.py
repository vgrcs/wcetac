from pathlib import Path
import re,subprocess
D=Path(__file__).resolve().parent
chars={'\\':r'\textbackslash{}','&':r'\&','%':r'\%','$':r'\$','#':r'\#','_':r'\_','{':r'\{','}':r'\}','~':r'\textasciitilde{}','^':r'\textasciicircum{}'}
def esc(s):return ''.join(chars.get(c,c)for c in s)
def inline(s):return esc(s.replace('**','').replace('`',''))
for name in ['WALKTHROUGH','PRESENTATION-DECISION']:
 lines=(D/(name+'.md')).read_text().splitlines();out=[r'\documentclass[10pt,a4paper]{article}',r'\usepackage[margin=22mm]{geometry}\usepackage[T1]{fontenc}\usepackage{lmodern}\usepackage{graphicx,longtable,array,hyperref,fancyvrb}\setlength{\parindent}{0pt}\setlength{\parskip}{6pt}\emergencystretch=3em\begin{document}'];i=0
 while i<len(lines):
  s=lines[i]
  if s.startswith('```'):
   block=[];i+=1
   while i<len(lines)and not lines[i].startswith('```'):block.append(lines[i]);i+=1
   out+=[r'\begin{Verbatim}[fontsize=\small]',*block,r'\end{Verbatim}']
  elif s.startswith('|'):
   tab=[]
   while i<len(lines)and lines[i].startswith('|'):
    cells=[x.strip()for x in lines[i].strip('|').split('|')]
    if not all(re.fullmatch('[-: ]+',x)for x in cells):tab.append(cells)
    i+=1
   i-=1;n=len(tab[0]);width=(1-.04*n)/n
   out+=[r'\par\noindent\begin{minipage}{\linewidth}{\scriptsize\begin{tabular}{'+''.join('p{'+str(width)+r'\linewidth}'for _ in range(n))+'}',r'\hline']
   for row in tab:out+=[' & '.join(inline(x)for x in row)+r' \\']
   out += [r'\hline\end{tabular}}\end{minipage}\par']
  elif s.startswith('!['):
   m=re.match(r'!\[(.*?)\]\((.*?)\)',s);path=m[2].replace('.svg','.pdf')
   out += [r'\begin{center}\includegraphics[width=\linewidth,height=.65\textheight,keepaspectratio]{'+path+r'}\par '+inline(m[1])+r'\end{center}']
  elif s.startswith('#'):
   level=len(s)-len(s.lstrip('#'));cmd={1:'section*',2:'subsection*',3:'subsubsection*'}.get(level,'paragraph');out+=['\\'+cmd+'{'+inline(s[level:].strip())+'}']
  elif s.startswith('    '):
   block=[]
   while i<len(lines)and lines[i].startswith('    '):block.append(lines[i][4:]);i+=1
   i-=1;out += [r'\begin{Verbatim}[fontsize=\small]',*block,r'\end{Verbatim}']
  elif re.match(r'^\d+\. ',s):out.append(r'\par\noindent '+inline(s))
  else:out.append(inline(s))
  i+=1
 out += [r'\end{document}'];(D/(name+'.tex')).write_text('\n'.join(out))
 r=subprocess.run(['pdflatex','-interaction=nonstopmode','-halt-on-error',name+'.tex'],cwd=D,capture_output=True,text=True)
 (D/(name+'-build.log')).write_text(r.stdout);assert r.returncode==0,r.stdout[-1600:]
