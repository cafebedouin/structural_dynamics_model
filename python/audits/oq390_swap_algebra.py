"""OQ-390: do commitment swaps act like portable operators, and does a hybrid reading average its poles?

  python python/audits/oq390_swap_algebra.py sheet        -> label_sheet.tsv (text only; NO metrics)
  python python/audits/oq390_swap_algebra.py run A|B      -> prints every pre-registered reading for rater A/B
Frozen by audits/2026-12-15_oq390_commitment_algebra/PREREGISTRATION.md. Run from repo root.
"""
import collections, hashlib, json, random, re, sys
import numpy as np
AUD = 'audits/2026-12-15_oq390_commitment_algebra/'
SEEDS = 'prolog/kernels/rebuild_2026-06-13/never_generated_seeds.json'
M = {'flash': ('flash2', 'flash3'), 'haiku': ('haiku2', 'haiku3'), 'sonnet': ('sonnet2', 'sonnet3'), 'stealth': ('stealth2', 'stealth3')}
AX = ['fixity', 'locus', 'categorical', 'continuity']          # substantive axes
CTRL = 'suspicion'                                             # positive control: near-synonym of extraction
LEAK = re.compile(r'\b(mountain|rope|snare|tangled|scaffold|piton|extracti\w*|epsilon|suppress\w*|coerc\w*|theater)\b|ε|\b0\.\d+', re.I)
PAT = re.compile(r'^narrative_ontology:constraint_stakeholder\(\s*[^,]+,\s*[^,]+,\s*(\w+),', re.M)
HYB = re.compile(r'hybrid|composite|balanc|proportional|integrat|synthes|overdetermin|reconcil|compromise|middle')
seeds = {s['constraint_id']: s for s in json.load(open(SEEDS))}

def sheet():
    ids = sorted(seeds); random.Random(390).shuffle(ids)
    with open(AUD + 'label_sheet.tsv', 'w') as f:
        for n, c in enumerate(ids):
            s = seeds[c]; f.write(f"{n}\t{s['kernel_id']}\t{s['reading_id']}\t{' '.join(s['human_readable'].split())}\n")
    print('rows', len(ids))

def labels(rater):
    key = {}
    for line in open(AUD + 'label_sheet.tsv'):
        n, k, rd, _ = line.rstrip('\n').split('\t'); key[int(n)] = next(c for c in (f'{k}__{rd}',) if c in seeds)
    L = {}
    for line in open(AUD + f'labels_{rater}.tsv'):
        p = line.rstrip('\n').split('\t')
        if not p[0].isdigit(): continue
        assert len(p) == 8, p
        v = [int(x) for x in p[1:7]]; assert all(x in (-1, 0, 1) for x in v[:5]) and v[5] in (0, 1), p
        assert key[int(p[0])] not in L, p; L[key[int(p[0])]] = dict(zip(AX + [CTRL, 'hybrid'], v), domain=p[7])
    assert len(L) == len(key), (len(L), len(key)); return L

def outcomes():
    D = {}
    for m in M.values():
        for l in m:
            d = json.load(open(f'outputs/coherent_a3966e7/pipeline_output.{l}.json')); assert d['manifest']['code_commit_short'] == 'a3966e7'
            D[l] = {x['id']: x for x in d['per_constraint']}
    ids = sorted(set.intersection(*[set(v) for v in D.values()]) & set(seeds))
    def drift(l, c):
        s = ((D[l][c].get('drift_trajectory') or {}).get('base_extractiveness') or {}).get('series') or []
        return s[-1]['v'] - s[0]['v'] if len(s) > 1 else np.nan
    def payer(l, c):
        h = PAT.findall(open(f'prolog/testsets_{l}/{c}.pl').read()); return np.mean([x == 'payer' for x in h]) if h else np.nan
    f = {'eps': lambda l, c: D[l][c]['base_extractiveness'], 'supp': lambda l, c: D[l][c]['suppression'], 'payer_share': payer, 'drift': drift}
    num = lambda v: v if isinstance(v, (int, float)) else np.nan
    return ids, {k: np.array([[np.mean([num(g(l, c)) for l in m]) for m in M.values()] for c in ids], float) for k, g in f.items()}

def groups(ids, good):
    g = collections.defaultdict(list)
    for i, c in enumerate(ids):
        if good[i]: g[seeds[c]['kernel_id']].append(i)
    return [np.array(v) for v in g.values() if len(v) > 1]

def centre(V, G): return np.vstack([V[g] - V[g].mean(0) for g in G])
def oof(X, y, fold):
    p = np.zeros(len(y))
    for f in np.unique(fold):
        tr = fold != f; p[~tr] = X[~tr] @ np.linalg.lstsq(X[tr].T @ X[tr] + np.eye(X.shape[1]), X[tr].T @ y[tr], rcond=None)[0]
    return p
def corr(a, b): return float(np.corrcoef(a, b)[0, 1]) if a.std() > 0 and b.std() > 0 else 0.0

def transfer(X, Y, G, n=1000, seed=390):
    """Held-out-kernel r of predicted vs observed within-kernel displacement; null permutes label rows within kernel."""
    rng = np.random.default_rng(seed); fold = np.concatenate([[i % 10] * len(g) for i, g in enumerate(G)])
    y = centre(Y[:, None], G)[:, 0]; Xc = centre(X, G); p = oof(Xc, y, fold)
    nul = [corr(oof(centre(X[:, :], [rng.permutation(g) for g in G]), y, fold), y) for _ in range(n)]
    return corr(p, y), float(np.quantile(nul, .95)), 1 - ((y - p) ** 2).sum() / (y ** 2).sum(), len(y), len(G)

def run(rater):
    L = labels(rater); ids, O = outcomes(); print('RATER', rater, 'common readings', len(ids))
    lab = {a: np.array([L[c][a] for c in ids], float) for a in AX + [CTRL, 'hybrid']}
    clean = np.array([not LEAK.search(' '.join(seeds[c].get(k, '') for k in ('summary', 'human_readable', 'expected_structural_delta'))) for c in ids])
    print('label counts', {a: dict(collections.Counter(v.astype(int).tolist())) for a, v in lab.items()}, 'clean', int(clean.sum()))
    S = np.column_stack([lab[a] for a in AX]); hashx = np.array([[int(hashlib.md5(c.encode()).hexdigest(), 16) % 3 - 1] for c in ids], float)
    print('\nT1 TRANSFER  r_heldout (null95) R2 | n readings, kernels')
    for o, V in O.items():
        ok = ~np.isnan(V).any(1); Y = V.mean(1)
        for st, gd in (('all', ok), ('clean', ok & clean)):
            G = groups(ids, gd)
            for nm, X in (('4 axes', S), ('suspicion[+ctrl]', lab[CTRL][:, None]), ('hash[-ctrl]', hashx)):
                r, q, r2, n, k = transfer(X, Y, G); print(f'{o:12s}{st:6s}{nm:18s} {r:+.3f} ({q:+.3f}) R2 {r2:+.3f} | {n} {k}')
            if o == 'eps': print('   per model, 4 axes:', {m: tuple(round(x, 3) for x in transfer(S, V[:, j], G, 300)[:2]) for j, m in enumerate(M)})
    Y = O['eps'].mean(1); ok = ~np.isnan(O['eps']).any(1)
    print('\nT2 PORTABILITY  eps displacement per +1 step of each axis (multi-axis OLS incl. suspicion), by domain')
    G = groups(ids, ok); X5 = np.column_stack([S, lab[CTRL]]); dom = {}
    kd = collections.defaultdict(list); [kd[seeds[c]['kernel_id']].append(L[c]['domain']) for c in ids]
    for k, v in kd.items(): dom[k] = collections.Counter(sorted(v)).most_common(1)[0][0]
    gdom = [dom[seeds[ids[g[0]]]['kernel_id']] for g in G]
    fit = lambda gs: np.linalg.lstsq(centre(X5, gs), centre(Y[:, None], gs)[:, 0], rcond=None)[0]
    rng = np.random.default_rng(1); bs = np.array([fit([G[i] for i in rng.integers(0, len(G), len(G))]) for _ in range(1000)])
    print('all', dict(zip(AX + [CTRL], [f'{b:+.3f} [{lo:+.3f},{hi:+.3f}]' for b, lo, hi in zip(fit(G), *np.quantile(bs, [.025, .975], axis=0))])))
    for d, n in collections.Counter(gdom).most_common():
        print(f'  {d:12s} kernels {n:3d}', dict(zip(AX + [CTRL], fit([g for g, x in zip(G, gdom) if x == d]).round(3).tolist())) if n >= 20 else 'too few')
    fold = np.concatenate([[sorted(set(gdom)).index(x)] * len(g) for g, x in zip(G, gdom)]); y = centre(Y[:, None], G)[:, 0]
    print('  leave-one-DOMAIN-out r, 4 axes', round(corr(oof(centre(S, G), y, fold), y), 3))
    print('\nT3 HYBRID LAW  hybrid minus mean of its non-hybrid siblings; null = which sibling is called hybrid')
    name = np.array([bool(HYB.search(seeds[c]['reading_id'])) for c in ids])
    for tag, h in (('rater', lab['hybrid'] == 1), ('name-regex', name)):
        for st, base in (('all', np.ones(len(ids), bool)), ('clean', clean)):
            for o, V in O.items():
                Y = V.mean(1); gs = [g for g in groups(ids, base & ~np.isnan(V).any(1)) if h[g].sum() == 1 and len(g) >= 3]
                if len(gs) < 15: print(tag, st, o, 'kernels', len(gs), 'too few'); continue
                dev = lambda g, i: Y[i] - np.delete(Y[g], list(g).index(i)).mean()
                mid = lambda g, i: float(np.delete(Y[g], list(g).index(i)).min() < Y[i] < np.delete(Y[g], list(g).index(i)).max())
                hi = [g[h[g]][0] for g in gs]; dv = np.array([dev(g, i) for g, i in zip(gs, hi)]); bt = None
                nd, nm_ = [], []
                for _ in range(2000):
                    pk = [rng.choice(g) for g in gs]; nd.append(np.mean([dev(g, i) for g, i in zip(gs, pk)])); nm_.append(np.mean([mid(g, i) for g, i in zip(gs, pk)]))
                ci = np.quantile([rng.choice(dv, len(dv)).mean() for _ in range(2000)], [.025, .975]).round(3)
                pm = [int(np.sign(np.mean([V[i, j] - np.delete(V[g, j], list(g).index(i)).mean() for g, i in zip(gs, hi)]))) for j in range(4)]
                print(f'{tag:10s} {st:5s} {o:11s} kernels {len(gs):3d} dev {dv.mean():+.3f} CI {ci.tolist()} null95|dev| {np.quantile(np.abs(nd), .95):.3f} | between-poles {np.mean([mid(g, i) for g, i in zip(gs, hi)]):.2f} null {np.mean(nm_):.2f} 95% {np.quantile(nm_, .95):.2f} | model signs {pm}')

if __name__ == '__main__':
    sheet() if sys.argv[1] == 'sheet' else run(sys.argv[2])
