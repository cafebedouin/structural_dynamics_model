"""OQ-390, test proposed by the Gemini and SubQ seats: do anonymous role x position tables track the READING or the authoring MODEL?
Gemini's spec: cell (role, attribute=value) is 1 if any party has it; Hamming distance between records. Post hoc. Run from repo root."""
import collections, itertools, re, sys
import numpy as np
from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_swap_algebra as q, oq390_commutation as m
PAT = re.compile(r'^narrative_ontology:constraint_stakeholder\(\s*[^,]+,\s*[^,]+,\s*(\w+),\s*(\w+),\s*(\w+),\s*(\w+),\s*(\w+)\s*\)', re.M)
R = {}
for l in [x for v in q.M.values() for x in v]:
    for c in q.seeds:
        p = Path(f'prolog/testsets_{l}/{c}.pl')
        if p.exists():
            t = PAT.findall(p.read_text())
            if t: R[l, c] = (frozenset((r, i, v) for r, *a in t for i, v in enumerate(a)), frozenset((r, w) for r, w, *_ in t))
fam = lambda l: l.rstrip('0123456789'); legs = sorted({k[0] for k in R})
for st in ('all', 'role-clean'):
    for which, nm in ((0, 'role x all attributes (Gemini)'), (1, 'role x power only')):
        out = collections.defaultdict(list)                          # per contest: distances of each kind
        for k, cs in m.K.items():
            cs = [c for c in cs if st == 'all' or c in m.CLEAN]
            if len(cs) < 2: continue
            d = collections.defaultdict(list); D = lambda a, b: len(R[a][which] ^ R[b][which]) / len(R[a][which] | R[b][which])
            rec = [(l, c) for l in legs for c in cs if (l, c) in R]
            for a, b in itertools.combinations(rec, 2):
                sm, sr, sl = fam(a[0]) == fam(b[0]), a[1] == b[1], a[0] == b[0]
                key = 'redraw' if sm and sr else 'same model, other reading' if sl else 'same reading, other model' if sr else 'both differ' if not sm else None
                if key: d[key].append(D(a, b))
            if len(d) == 4: [out[x].append(np.mean(v)) for x, v in d.items()]
        n = len(out['redraw']); g = np.array(out['same model, other reading']) - np.array(out['same reading, other model']); e = np.array(out['both differ']) - np.array(out['same reading, other model']); rng = np.random.default_rng(1)
        ci = lambda v: np.quantile([rng.choice(v, n).mean() for _ in range(2000)], [.025, .975]).round(3).tolist()
        print(f'{st:10s} {nm:32s} contests {n} | normalised distance', {x: round(float(np.mean(v)), 3) for x, v in out.items()})
        print(f'     reading effect across models (both differ - same reading) {e.mean():+.3f} {ci(e)} | reading beats model? (>0 yes) {g.mean():+.3f} {ci(g)}')
