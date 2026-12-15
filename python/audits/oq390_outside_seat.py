"""OQ-390 outside seat (SubQ Savant 1.4). Frozen by ADDENDUM_outside_seat.md. Run from repo root.
  slices <dir>   write the text-only slices     heldout <dir> <axes.json>   write the held-out coding slices
  run            print O1-O5 from labels_C.tsv, seat_axes.json, seat_codes.tsv
"""
import collections, hashlib, json, os, sys
import numpy as np
sys.path.insert(0, 'python/audits'); import oq390_swap_algebra as q
AUD = q.AUD; OUT = ['eps', 'supp', 'payer_share', 'drift']
half = lambda k: int(hashlib.md5(('oq390' + k).encode()).hexdigest(), 16) % 2      # 0 = shown to the seat, 1 = held out
one = lambda c: ' '.join(q.seeds[c]['human_readable'].split())

def rows(h):
    ids, O = q.outcomes(); ok = ~np.any([np.isnan(V).any(1) for V in O.values()], 0)
    G = [g for g in q.groups(ids, ok) if half(q.seeds[ids[g[0]]]['kernel_id']) == h]; return ids, O, G

def slices(d):
    for r, part in enumerate(np.array_split(open(AUD + 'label_sheet.tsv').read().splitlines(), 3)):
        os.makedirs(f'{d}/rate{r}', exist_ok=True); open(f'{d}/rate{r}/rows.tsv', 'w').write('\n'.join(part) + '\n')
    ids, O, G = rows(0); os.makedirs(f'{d}/discover', exist_ok=True)
    with open(f'{d}/discover/contests.tsv', 'w') as f:
        f.write('contest\tposition\tclaim\tM1\tM2\tM3\tM4\n')
        for g in G:
            Z = np.column_stack([V.mean(1)[g] - V.mean(1)[g].mean() for V in O.values()])
            for i, z in zip(g, Z): s = q.seeds[ids[i]]; f.write('\t'.join([s['kernel_id'], s['reading_id'], one(ids[i])] + [f'{v:+.2f}' for v in z]) + '\n')
    print('discovery contests', len(G), 'held-out contests', len(rows(1)[2]))

def heldout(d, axes):
    ids, O, G = rows(1); idx = [i for g in G for i in g]; np.random.default_rng(39).shuffle(idx); ax = json.load(open(axes))['axes']; assert len(ax) == 4
    for p, part in enumerate(np.array_split(idx, 2)):
        os.makedirs(f'{d}/code{p}', exist_ok=True)
        open(f'{d}/code{p}/axes.txt', 'w').write('\n\n'.join(f"AXIS {n+1}: {a['name']}\n+1 = {a['plus']}\n-1 = {a['minus']}\n0 = neither, or the claim does not say" for n, a in enumerate(ax)) + '\n')
        open(f'{d}/code{p}/rows.tsv', 'w').write(''.join(f"{i}\t{q.seeds[ids[i]]['kernel_id']}\t{q.seeds[ids[i]]['reading_id']}\t{one(ids[i])}\n" for i in part))
    print('held-out rows', len(idx))

def run():
    ids, O = q.outcomes(); L = {r: q.labels(r) for r in 'ABC'}; tr = lambda *a, **k: tuple(round(x, 3) for x in q.transfer(*a, **k)[:2])
    clean = np.array([not q.LEAK.search(' '.join(q.seeds[c].get(k, '') for k in ('summary', 'human_readable', 'expected_structural_delta'))) for c in ids])
    X = {r: np.array([[L[r][c][a] for a in q.AX] for c in ids], float) for r in 'ABC'}; sus = {r: np.array([L[r][c][q.CTRL] for c in ids], float) for r in 'ABC'}
    print('O1 rater agreement (kappa)')
    for a in q.AX + [q.CTRL, 'hybrid']:
        def kap(r, s):
            x = np.array([L[r][c][a] for c in ids]); y = np.array([L[s][c][a] for c in ids]); pe = sum((x == t).mean() * (y == t).mean() for t in (-1, 0, 1)); return round(((x == y).mean() - pe) / (1 - pe), 2)
        print('  ', a, {r + s: kap(r, s) for r, s in ('AB', 'AC', 'BC')})
    print('\nO2 HELD-OUT LEG: labels vs the SubQ-authored stories (never in any earlier pass)')
    J = {}
    for c in ids:
        p = f'json_subq/{c}.json'
        if os.path.exists(p): b = json.load(open(p))['base_properties']; J[c] = (b['extractiveness'], b['suppression'])
    E = np.array([J.get(c, (np.nan, np.nan)) for c in ids], float); print('  readings matched', int((~np.isnan(E[:, 0])).sum()))
    Y4 = O['eps'].mean(1)
    for st, gd in (('all', ~np.isnan(E[:, 0])), ('clean', clean & ~np.isnan(E[:, 0]))):
        G = q.groups(ids, gd); print(f'  {st}: SubQ vs four-model eps displacement r', round(q.corr(q.centre(E[:, :1], G)[:, 0], q.centre(Y4[:, None], G)[:, 0]), 3))
        for r in 'ABC': print(f'    rater {r}: 4 axes r,null95', tr(X[r], E[:, 0], G), 'suspicion', tr(sus[r][:, None], E[:, 0], G))
    print('\nO3 THE SEAT\'S OWN AXES on held-out contests')
    ax = json.load(open(AUD + 'seat_axes.json'))['axes']; C = {}
    for line in open(AUD + 'seat_codes.tsv'):
        p = line.split('\t')
        if p[0].strip().isdigit(): C[int(p[0])] = [int(x) for x in p[1:5]]
    _, _, G1 = rows(1); need = {i for g in G1 for i in g}; assert set(C) == need, (len(C), len(need))
    S = np.zeros((len(ids), 4)); S[list(C)] = list(C.values()); rng = np.random.default_rng(3)
    for st in ('all', 'clean'):
        ok = np.zeros(len(ids), bool); ok[list(need)] = True; G = q.groups(ids, ok & (clean if st == 'clean' else True))
        print(f'  {st}: contests {len(G)} readings {sum(map(len, G))}')
        for m, o in enumerate(OUT):
            w = np.array([a['predicts'][m] for a in ax], float); y = q.centre(O[o].mean(1)[:, None], G)[:, 0]; s = S @ w
            nul = [q.corr(q.centre(s[:, None], [rng.permutation(g) for g in G])[:, 0], y) for _ in range(2000)]
            print(f'    {o:12s} frozen signed prediction r {q.corr(q.centre(s[:, None], G)[:, 0], y):+.3f} (null95 {np.quantile(nul, .95):+.3f})', '| refit: seat', tr(S, O[o].mean(1), G), *(f'{r} {tr(X[r], O[o].mean(1), G)}' for r in 'AB'))
        for a, col in zip(ax, S.T): print(f"      axis {a['name'][:50]:50s} nonzero {int((col[[i for g in G for i in g]] != 0).sum()):3d}  eps r {q.corr(q.centre(col[:, None], G)[:, 0], q.centre(O['eps'].mean(1)[:, None], G)[:, 0]):+.3f}")
    print('\nO4 T2 on the CLEAN stratum (eps per +1 step, bootstrap CI over kernels)')
    G = q.groups(ids, clean)
    for r in 'ABC':
        X5 = np.column_stack([X[r], sus[r]]); fit = lambda gs: np.linalg.lstsq(q.centre(X5, gs), q.centre(Y4[:, None], gs)[:, 0], rcond=None)[0]
        b = np.array([fit([G[i] for i in rng.integers(0, len(G), len(G))]) for _ in range(1000)]); print('  ', r, {a: f'{m:+.3f} [{lo:+.3f},{hi:+.3f}]' for a, m, lo, hi in zip(q.AX + [q.CTRL], fit(G), *np.quantile(b, [.025, .975], axis=0))})
    print('\nO5 HYBRID DISCOUNT after removing the five-axis prediction (is "hybrid" just "not absolute"?)')
    for st, gd in (('all', np.ones(len(ids), bool)), ('clean', clean)):
        G = q.groups(ids, gd)
        for r in 'ABC':
            h = np.array([L[r][c]['hybrid'] for c in ids], float); X6 = np.column_stack([h, X[r], sus[r]])
            for o in ('eps', 'supp'):
                y = O[o].mean(1)[:, None]; f = lambda gs, XX: np.linalg.lstsq(q.centre(XX, gs), q.centre(y, gs)[:, 0], rcond=None)[0][0]
                b = [f([G[i] for i in rng.integers(0, len(G), len(G))], X6) for _ in range(1000)]
                print(f'  {st:5s} {r} {o:4s} hybrid alone {f(G, h[:, None]):+.3f}  with axes {f(G, X6):+.3f} CI {np.quantile(b, [.025, .975]).round(3).tolist()}')

if __name__ == '__main__':
    {'slices': slices, 'heldout': heldout, 'run': run}[sys.argv[1]](*sys.argv[2:])
