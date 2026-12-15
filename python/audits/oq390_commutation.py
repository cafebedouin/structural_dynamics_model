"""OQ-390 arm 2: does swapping the commitment move the SAME NAMED party, and do parties move differently (non-commuting axes)?
Read-only across the observer/committer seam: reads authored stakeholder facts, feeds nothing back. Frozen by ADDENDUM_commutation.md.
  coverage | run     (coverage prints counts of matched names only, never a role)
"""
import collections, itertools, re, sys
import numpy as np
from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_swap_algebra as q
PAT = re.compile(r'^narrative_ontology:constraint_stakeholder\(\s*[^,]+,\s*([^,]+),\s*(\w+),\s*(\w+),', re.M)
ROLE = re.compile(r'victim|beneficiar|payer|\bpays?\b|\bbears?\b|\bcosts?\b|\bbenefits?\b', re.I)
B = {'beneficiary': 1, 'payer': -1}
LEGS = [l for m in q.M.values() for l in m] + ['subq']
txt = lambda c: ' '.join(q.seeds[c].get(k, '') for k in ('summary', 'human_readable', 'expected_structural_delta'))
CLEAN = {c for c in q.seeds if not ROLE.search(txt(c))}
H = {}
for l in LEGS:
    for c in q.seeds:
        p = Path(f'prolog/testsets_{l}/{c}.pl')
        if p.exists():
            d = collections.defaultdict(list); [d[n.strip()].append((r, w)) for n, r, w in PAT.findall(p.read_text())]
            H[l, c] = {n: v[0] for n, v in d.items() if len(v) == 1}
K = collections.defaultdict(list); [K[s['kernel_id']].append(c) for c, s in q.seeds.items()]

def triples(m, st):
    """(kernel, r1, r2, name, seat in r1 draw a, seat in r2 draw a, seat in r1 draw b): swap and redraw scored on the SAME parties."""
    for k, cs in K.items():
        for r1, r2 in itertools.permutations([c for c in cs if st == 'all' or c in CLEAN], 2):
            for a, b in (m, m[::-1]):
                x, y, z = H.get((a, r1), {}), H.get((a, r2), {}), H.get((b, r1), {})
                for n in x.keys() & y.keys() & z.keys(): yield k, r1, r2, a, n, x[n], y[n], z[n]
b = lambda s: B.get(s[0], 0)
flip = lambda s, t: float(b(s) * b(t) == -1)

def boot(rows, f, n=2000, seed=5):
    by = collections.defaultdict(list); [by[r[0]].append(r) for r in rows]; ks = sorted(by); rng = np.random.default_rng(seed)
    v = [f([r for i in rng.integers(0, len(ks), len(ks)) for r in by[ks[i]]]) for _ in range(n)]; return np.nanquantile(v, [.025, .975]).round(3).tolist()
mean = lambda v: float(np.mean(v)) if len(v) else float('nan')

def trade(rows):
    """Share of reading pairs with >=2 matched parties in which one party gains and another loses: swap vs redraw."""
    g = collections.defaultdict(list); [g[r[:4]].append(r) for r in rows]; s, d = [], []
    for v in g.values():
        if len(v) < 2: continue
        ds = [b(r[6]) - b(r[5]) for r in v]; dd = [b(r[7]) - b(r[5]) for r in v]
        s.append(min(ds) < 0 < max(ds)); d.append(min(dd) < 0 < max(dd))
    return mean(s), mean(d), len(s)

def coverage():
    print('role-clean seeds', len(CLEAN), 'of', len(q.seeds))
    for st in ('all', 'clean'):
        R = [r for m in q.M.values() for r in triples(m, st)]; print(st, 'party triples', len(R), 'kernels', len({r[0] for r in R}), 'pairs with >=2 parties', trade(R)[2])

def run():
    for st in ('all', 'clean'):
        P = {m: list(triples(v, st)) for m, v in q.M.items()}; R = sum(P.values(), []); print(f'\n=== {st}: triples {len(R)} kernels {len({r[0] for r in R})}')
        if len(R) < 30: print('too few'); continue
        f = lambda rs: mean([flip(r[5], r[6]) for r in rs]) - mean([flip(r[5], r[7]) for r in rs])
        print(f"P1 payer<->beneficiary flip: commitment swap {mean([flip(r[5], r[6]) for r in R]):.3f}  redraw floor {mean([flip(r[5], r[7]) for r in R]):.3f}  excess {f(R):+.3f} CI {boot(R, f)} per model {({m: round(f(v), 3) for m, v in P.items()})}")
        s, d, n = trade(R); print(f"P2 parties trade places: swap {s:.3f} redraw {d:.3f} n pairs {n} excess {s - d:+.3f} CI {boot(R, lambda rs: trade(rs)[0] - trade(rs)[1], 500)} per model {({m: round(trade(v)[0] - trade(v)[1], 3) for m, v in P.items()})}")
        print('P4 flip excess by the party\'s power in reading 1')
        for w in ('institutional', 'powerful', 'organized', 'moderate', 'powerless', 'analytical'):
            v = [r for r in R if r[5][1] == w]
            if len(v) >= 30: print(f'   {w:14s} n {len(v):5d} swap {mean([flip(r[5], r[6]) for r in v]):.3f} redraw {mean([flip(r[5], r[7]) for r in v]):.3f} excess {f(v):+.3f} CI {boot(v, f)}')
        g = lambda rs: f([r for r in rs if r[5][1] == 'institutional']) - f([r for r in rs if r[5][1] == 'powerless']); print('   institutional minus powerless', round(g(R), 3), boot(R, g))
        # P3: does the same named party move the same way in two different models?
        D = collections.defaultdict(dict)
        for l in LEGS:
            for k, cs in K.items():
                for r1, r2 in itertools.combinations(sorted(c for c in cs if st == 'all' or c in CLEAN), 2):
                    x, y = H.get((l, r1), {}), H.get((l, r2), {})
                    for n in x.keys() & y.keys(): D[k, r1, r2, n][l] = b(y[n]) - b(x[n])
        fam = lambda l: l.rstrip('0123456789'); prs = [(u, v, key[0]) for key, d in D.items() for (p, u), (s_, v) in itertools.combinations(d.items(), 2) if fam(p) != fam(s_) and 'subq' not in (p, s_)]
        sub = [(d['subq'], v, key[0]) for key, d in D.items() if 'subq' in d for l, v in d.items() if l != 'subq']
        for nm, pr in (('four models', prs), ('SubQ (held-out author) vs the four', sub)):
            mv = [(u, v) for u, v, _ in pr if u and v]; print(f'P3 {nm}: cross-model pairs {len(pr)} r {q.corr(np.array([p[0] for p in pr], float), np.array([p[1] for p in pr], float)) if len(pr) > 2 else float("nan"):+.3f} | both moved {len(mv)}, same direction {mean([u * v > 0 for u, v in mv]):.3f} (chance .5), kernels {len({p[2] for p in pr})}')
        ex = collections.Counter((r[0], r[1].split("__")[1], r[2].split("__")[1], r[4], r[5][0], r[6][0]) for r in R if flip(r[5], r[6]) and not flip(r[5], r[7])); print('most repeated flips', ex.most_common(6))

if __name__ == '__main__': {'coverage': coverage, 'run': run}[sys.argv[1]]()
