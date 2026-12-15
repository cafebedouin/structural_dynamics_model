"""OQ-390, Grok seat's replicated support: which (role, power) cells survive every reading of a contest, and is that more than the menu gives?
Support of a reading = cells present in at least 6 of its 8 records (4 models x 2 draws). Null: same-size groups of readings from DIFFERENT contests. Post hoc."""
import collections, re, sys
import numpy as np
from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_swap_algebra as q, oq390_commutation as m
PAT = re.compile(r'^narrative_ontology:constraint_stakeholder\(\s*[^,]+,\s*[^,]+,\s*(\w+),\s*(\w+),', re.M)
legs = [x for v in q.M.values() for x in v]; S = {}
for c in q.seeds:
    t = [set(PAT.findall(p.read_text())) for l in legs if (p := Path(f'prolog/testsets_{l}/{c}.pl')).exists()]; t = [x for x in t if x]
    if len(t) == 8: n = collections.Counter(z for x in t for z in x); S[c] = {z for z, k in n.items() if k >= 6}
rng = np.random.default_rng(7)
for st in ('all', 'role-clean'):
    ok = [c for c in S if st == 'all' or c in m.CLEAN]; G = [g for cs in m.K.values() if len(g := [c for c in cs if c in ok]) >= 2]; pool = [c for g in G for c in g]
    fix = lambda gs: collections.Counter(z for g in gs for z in set.intersection(*[S[c] for c in g])); obs = fix(G); N = len(G); nul = []
    for _ in range(500):
        p = list(rng.permutation(pool)); i = 0; gs = []
        for g in G: gs.append(p[i:i + len(g)]); i += len(g)
        nul.append(fix(gs))
    print(f'\n{st}: contests {N}, readings {len(pool)}, mean stable cells per reading {np.mean([len(S[c]) for c in pool]):.2f}')
    print(f"{'cell':32s} in a reading | fixed across all readings of a contest | unrelated readings (95%)")
    base = collections.Counter(z for c in pool for z in S[c])
    for z, k in base.most_common(9):
        v = [x[z] / N for x in nul]; print(f"{' / '.join(z):32s} {k / len(pool):.2f}         | {obs[z] / N:.2f}                                  | {np.mean(v):.2f} ({np.quantile(v, .95):.2f})")
