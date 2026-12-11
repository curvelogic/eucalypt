#!/usr/bin/env python3
"""runcases.py CASEFILE BIN[,BIN...]  -- each case line 'id | expr' ; header lines before '---'.
Prints value (compact JSON) or first error line, warnings, and the cooked form of r."""
import sys, subprocess, os, json, re, tempfile
cf, bins = sys.argv[1], sys.argv[2].split(',')
env = dict(os.environ, NO_COLOR='1')
txt = open(cf).read()
header, body = txt.split('\n---\n', 1)
d = tempfile.mkdtemp(dir=os.path.dirname(os.path.abspath(cf)))
for line in body.splitlines():
    if not line.strip() or line.startswith('#'): continue
    cid, expr = [x.strip() for x in line.split('|', 1)]
    path = os.path.join(d, cid + '.eu')
    open(path, 'w').write(header + '\nr: ' + expr + '\n')
    print(f'### {cid}: {expr}')
    for b in bins:
        bn = os.path.basename(b)
        p = subprocess.run(['timeout', '60', b, path, '-e', 'r', '-j'], capture_output=True, text=True, env=env)
        out = p.stdout.strip()
        try: out = json.dumps(json.loads(out), separators=(',', ':'))
        except Exception: pass
        errs = [l for l in p.stderr.splitlines() if re.match(r'^(error|warning)', l)]
        notes = [l.strip() for l in p.stderr.splitlines() if re.search(r'\^\^\^.*\S', l) or l.strip().startswith('= note')]
        res = out if out else ''
        print(f'  [{bn}] {res}  {" | ".join(errs[:2])}  {" | ".join(notes[:2])}')
        if os.environ.get('COOK'):
            c = subprocess.run(['timeout','30',b,'dump','cooked',path],capture_output=True,text=True,env=env).stdout
            m = re.findall(r'^\s+r = (.*?)(?=^in |\Z)', c.split('\nin let ')[-1], re.S|re.M)
            if m: print('      cooked: ' + ' '.join(m[0].split())[:220])
