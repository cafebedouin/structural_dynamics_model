"""POST HOC, descriptive: authored cs_structure fields against the OQ-390 world labels, 283 stories, five contests. No role is read."""
import sys, json, collections; from pathlib import Path
sys.path.insert(0, 'python/audits'); import oq390_world_label as w
V = w.records(); _, C = w.consensus(); n = collections.Counter(); X = collections.defaultdict(collections.Counter); G = collections.defaultdict(lambda: collections.defaultdict(collections.Counter))
for (k, r, f, l, _), c in zip(V, C):
    s = json.loads(Path(f'json_{l}/{k}__{r}.json').read_text()).get('cs_structure') or {}; d = s.get('drift_state') or {}
    n['stories'] += 1; n['drift'] += bool(d); n['authority'] += bool(s.get('authority_grounding')); n['frame'] += bool(s.get('reference_frame')); n['codification'] += bool(s.get('kernel_codification'))
    X[c][f"{d.get('direction')}"] += 1; X[c + ' magnitude'][str(d.get('magnitude'))] += 1; X[c + ' acknowledged'][str(d.get('acknowledged'))] += 1
    for a in ('authority_grounding', 'kernel_codification'): G[k, a][r][str(s.get(a))] += 1
    for a in ('direction', 'magnitude', 'acknowledged'): G[k, a][r][str(d.get(a))] += 1
print('coverage', dict(n)); print('\nby world label')
for c in X: print(f'  {c:26s}', dict(X[c].most_common()))
for a in ('authority_grounding', 'kernel_codification', 'direction', 'magnitude', 'acknowledged'):
    print('\n' + a)
    for k in w.m.P:
        for r in w.m.R[k]: print(f'  {k[:20]:20s} {r:32s}', dict(G[k, a][r].most_common()))
