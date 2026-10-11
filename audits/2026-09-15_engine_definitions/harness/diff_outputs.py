#!/usr/bin/env python3
"""Per-constraint diff of two classify_corpus outputs (pre vs post engine change).
Usage: diff_outputs.py pre.json post.json [--list N]"""
import json, sys
from collections import Counter

pre = json.load(open(sys.argv[1])); post = json.load(open(sys.argv[2]))
n_list = int(sys.argv[sys.argv.index("--list") + 1]) if "--list" in sys.argv else 40
P = {e["id"]: e for e in pre["per_constraint"]}; Q = {e["id"]: e for e in post["per_constraint"]}
assert set(P) == set(Q), f"id sets differ: {len(set(P) ^ set(Q))}"
seats = ("powerless", "moderate", "institutional", "analytical")
changed = []; trans = Counter(); sigtrans = Counter(); seat_ct = Counter()
for cid in sorted(P):
    a, b = P[cid], Q[cid]
    pa, pb = a.get("perspectives") or {}, b.get("perspectives") or {}
    sa, sb = a.get("signature"), b.get("signature")
    moved = [s for s in seats if pa.get(s) != pb.get(s)]
    if moved or sa != sb:
        changed.append((cid, a.get("claimed_type"), pa, pb, sa, sb))
        for s in moved:
            seat_ct[s] += 1; trans[(pa.get(s), pb.get(s))] += 1
        if sa != sb: sigtrans[(sa, sb)] += 1
print(f"constraints={len(P)} changed(any seat or signature)={len(changed)} "
      f"type-changed={sum(1 for c in changed if c[2] != c[3])} signature-changed={sum(1 for c in changed if c[4] != c[5])}")
print(f"by seat: {dict(seat_ct)}")
print("type transitions:"); [print(f"  {n:4d}  {a} -> {b}") for (a, b), n in trans.most_common(15)]
print("signature transitions:"); [print(f"  {n:4d}  {a} -> {b}") for (a, b), n in sigtrans.most_common(10)]
print(f"\nfirst {n_list} changed (id | claim | analytical pre->post | seats pre->post | sig pre->post):")
for cid, cl, pa, pb, sa, sb in changed[:n_list]:
    fmt = lambda d: "/".join(str(d.get(s))[:6] for s in seats)
    print(f"  {cid[:52]:<52} {str(cl):<13} {str(pa.get('analytical')):<12}->{str(pb.get('analytical')):<12} {fmt(pa)} -> {fmt(pb)}  {sa}->{sb}")
