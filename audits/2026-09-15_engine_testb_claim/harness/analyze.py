#!/usr/bin/env python3
"""Score Test B results against PREREGISTRATION.md.  Usage: analyze.py results.jsonl"""
import json
import sys
from collections import Counter, defaultdict

path = sys.argv[1] if len(sys.argv) > 1 else "results.jsonl"
rows = [json.loads(l) for l in open(path, encoding="utf-8") if l.strip()]
by = defaultdict(dict)   # c -> phase/to -> v
meta = {}
errors = []
for r in rows:
    if r["phase"] == "error":
        errors.append(r); continue
    key = r["phase"] if r["phase"] in ("baseline", "post") else ("selfdiff" if r["phase"] == "selfdiff" else r["to"])
    by[r["c"]][key] = r["v"]; meta[r["c"]] = r["from"]
cs = sorted(by)
n_over = sum(1 for r in rows if r["phase"] in ("overlay", "selfdiff"))
print(f"constraints={len(cs)} overlay rows={n_over} errors={len(errors)}")
for e in errors[:5]:
    print("  ERROR", e["c"], e["to"], str(e["v"])[:160])

def same(a, b): return json.dumps(a, sort_keys=True) == json.dumps(b, sort_keys=True)

# ---- controls ----------------------------------------------------------------
void = []
for c in cs:
    b = by[c].get("baseline"); s = by[c].get("selfdiff"); p = by[c].get("post")
    if b is None or s is None or p is None: void.append((c, "missing phase")); continue
    if not same(b, s): void.append((c, "SELFDIFF != baseline"))
    if not same(b, p): void.append((c, "POST != baseline (restore/cache)"))
print(f"\n== controls 1+2 (self-diff, restore): violations={len(void)}")
for c, why in void[:10]: print("   ", c, why)

# positive control: OQ-122 reproduction
c0 = "radiative_levitation_stratification"
if c0 in by and "tangled_rope" in by[c0]:
    b, m = by[c0]["baseline"], by[c0]["tangled_rope"]
    t1b = [x for x in b["mismatches"] if x[1] == "type_1_false_summit"]
    t1m = [x for x in m["mismatches"] if x[1] == "type_1_false_summit"]
    print(f"\n== control 3 (OQ-122 reproduction on {c0}): seats same={same(b['seats'], m['seats'])} "
          f"signature {b['signature']}->{m['signature']} type_1 fires baseline={len(t1b)} after={len(t1m)}")
    print(f"   seats baseline={b['seats']}")

# corpus-wide S1 construction check: type_1 stops under any non-mountain overlay
s1_viol = 0; s1_n = 0
for c in cs:
    b = by[c]["baseline"]
    if meta[c] != "mountain": continue
    if any(x[1] == "type_1_false_summit" for x in b["mismatches"]):
        for t in ("rope", "tangled_rope", "snare", "scaffold", "piton"):
            if t in by[c]:
                s1_n += 1
                if any(x[1] == "type_1_false_summit" for x in by[c][t]["mismatches"]): s1_viol += 1
print(f"== control 3b (type_1 stops under non-mountain overlay): checked={s1_n} violations={s1_viol}")

# negative control S3: type_5 set invariant
s3_viol = 0
for c in cs:
    base5 = sorted(x for x in by[c]["baseline"]["mismatches"] if x[1] == "type_5_piton_as_snare")
    for t, v in by[c].items():
        if t in ("baseline", "post", "selfdiff"): continue
        if sorted(x for x in v["mismatches"] if x[1] == "type_5_piton_as_snare") != base5: s3_viol += 1
print(f"== control 4 (S3 type_5 invariant): violations={s3_viol}")

# ---- K1: computed type follows the claim ---------------------------------------
print("\n== K1: dr_type at any standard seat changes under a claim-only overlay")
k1 = []; trans = Counter(); seat_ct = Counter()
for c in cs:
    b = by[c]["baseline"]
    for t, v in by[c].items():
        if t in ("baseline", "post", "selfdiff"): continue
        if not same(b["seats"], v["seats"]):
            k1.append((c, meta[c], t))
            for seat in b["seats"]:
                if b["seats"][seat] != v["seats"].get(seat):
                    seat_ct[seat] += 1
                    trans[(b["seats"][seat], v["seats"].get(seat), b["signature"], v["signature"])] += 1
k1_cs = sorted({c for c, _, _ in k1})
print(f"   K1 count: {len(k1)} (constraint,overlay) pairs over {len(k1_cs)} constraints of {len(cs)}")
print(f"   by seat: {dict(seat_ct)}")
print("   top transitions (type_before -> type_after | sig_before -> sig_after):")
for (tb, ta, sb, sa), n in trans.most_common(12): print(f"     {n:4d}  {tb} -> {ta} | {sb} -> {sa}")
by_from_to = Counter((f, t) for _, f, t in k1)
print(f"   by (claim_from -> claim_to): {dict(by_from_to.most_common(10))}")
print(f"   constraints: {k1_cs[:15]}{' ...' if len(k1_cs) > 15 else ''}")

# ---- K2: signature follows the claim ------------------------------------------
print("\n== K2: constraint_signature changes under a claim-only overlay")
k2 = Counter(); k2_cs = set()
for c in cs:
    b = by[c]["baseline"]
    for t, v in by[c].items():
        if t in ("baseline", "post", "selfdiff"): continue
        if b["signature"] != v["signature"]:
            k2[(b["signature"], v["signature"], meta[c], t)] += 1; k2_cs.add(c)
print(f"   K2 pairs: {sum(k2.values())} over {len(k2_cs)} constraints")
for (sb, sa, f, t), n in k2.most_common(12): print(f"     {n:4d}  {sb} -> {sa}   (claim {f} -> {t})")

# gate readouts: do they flip as predicted?
print("\n== gates S4/S5/S6 readouts under overlay (should track the overlay claim)")
g = Counter()
for c in cs:
    for t, v in by[c].items():
        if t in ("baseline", "post", "selfdiff"): continue
        g[("claimed_natural=explicit", t == "mountain", v["claimed_natural"] == "explicit_mountain_claim")] += 1
        g[("appears_as_rope=explicit", t == "rope", v["appears_as_rope"] == "explicit_rope_claim")] += 1
        g[("nl_chain", t == "mountain", v["nl_chain"])] += 1
for (name, cond, val), n in sorted(g.items()): print(f"   {name:<26} overlay_is_target={cond!s:<5} readout={val!s:<5} n={n}")

# ---- K3: audit verdicts move the wrong way -----------------------------------
print("\n== K3: dr_claim_mismatch consistency with its own clause")
k3 = 0; k3ex = []
for c in cs:
    for t, v in by[c].items():
        if t in ("baseline", "post", "selfdiff"): continue
        for seat, kind, sev in v["mismatches"]:
            comp = v["seats"].get(seat)
            if kind == "type_1_false_summit" and not (t == "mountain" and comp != "mountain"): k3 += 1; k3ex.append((c, t, seat, kind, comp))
            if kind == "type_3_snare_as_rope" and not (t == "rope"): k3 += 1; k3ex.append((c, t, seat, kind, comp))
        if t == "mountain":
            for seat, comp in v["seats"].items():
                if comp not in ("mountain", "unknown", "error", "fail") and not any(x[0] == seat and x[1] == "type_1_false_summit" for x in v["mismatches"]):
                    k3 += 1; k3ex.append((c, t, seat, "type_1 MISSING", comp))
print(f"   K3 violations: {k3}")
for x in k3ex[:8]: print("    ", x)

# S7 severity flip
print("\n== S7: signature_diagnostic_severity for constructed_high_extraction stories")
s7 = Counter()
for c in cs:
    for t, v in by[c].items():
        if t in ("baseline", "post", "selfdiff"): continue
        if v["signature"] == "constructed_high_extraction": s7[(t == "mountain", v["sig_severity"])] += 1
print(f"   {dict(s7) or 'no CHE stories'}")
